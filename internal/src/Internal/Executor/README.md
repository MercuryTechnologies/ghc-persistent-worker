# Executors

An executor is a subprocess of the worker that runs evaluations, so that
evaluated code runs apart from the worker's own process and state. The build
names each executor with an id. The worker starts it on first use and talks
to it over a gRPC socket.

The code is split by side:

- `Internal.Executors.*` runs in the **worker**: the registry of executor
  processes, spawning and respawning them, and preparing requests.
- `Internal.Executor.*` runs in the **executor process**: its GHC session,
  what it has loaded, and running tasks.

## Tasks

- `EvaluateHpt` restores the target's unit from the worker's cache and
  evaluates an expression in the executor's own home package table.
- `EvaluateGbc` loads the bytecode files named in the request that the
  executor does not have yet, then runs an entry point. It needs a GHC with
  the bytecode file backport and the `staged-evaluation` feature.
- `EvictModules` unloads modules that the worker evicted, and forgets them
  and their dependents.

## Rules

- **A request is self-contained.** An `EvaluateGbc` request carries the
  whole closure of its entry point: every home module, in dependency order,
  with its bytecode file, hash and direct imports. So tasks may run
  concurrently and in any order, and a fresh executor can serve any of them.
- **The executor alone knows what it has loaded.** The worker keeps no
  record of an executor's modules. It only caches the hashes of bytecode
  files.
- **Loading is exclusive, running is not.** All executor state is in one
  `MVar`, held while loading. Entry points run outside it.
- **A failed load forgets everything.** The record of loaded modules is
  cleared, so the next request loads all it needs again.

## Modules

Worker side:

- `Executors.Registry`: the executor processes, and the bytecode hash cache
  shared by all of them.
- `Executors.Env`: the resources executor lifecycle management needs.
- `Executors.Lifecycle`: looking up, spawning and replacing an executor, and
  sending it a task.
- `Executors.Process`: the process itself, its start, socket and exit.
- `Executors.Closure`: the modules, packages and libraries an entry point
  needs, with bytecode files and hashes.
- `Evaluation.Staged`: checking the expression and building the
  `EvaluateGbc` request.

Executor side:

- `Executor.Session`: the executor's state. One GHC session for its life,
  the loaded modules, the native libraries and the generation counter, with
  a temporary home unit per request.
- `Executor.LoaderUpdate`: which modules of a request to load (missing,
  changed, and their dependents), and which loaded modules to forget (stale
  ones outside the request).
- `Executor.Load`: reading bytecode files, linking them, running the entry
  point, eviction.
- `Executor.Evaluation`: dispatching a task to its handler.
- `Executor.Run`: the process's main loop, serving tasks, sending status
  events, and exiting on stdin EOF.
- `Executor.Output` and `Executor.CallbackHandle`: capturing a task's stdout
  and stderr and streaming them to the caller.

## Loading

For a request, `LoaderUpdate` marks a module of the closure as outdated if
it is not loaded, has another hash, or imports an outdated module. Loaded
modules outside the closure that depend on a replaced module are forgotten,
so a later request loads them again. `Load` reads only the outdated modules'
bytecode files and links them with the executor's generation counter as
their timestamp, since GHC replaces a loaded module only when the timestamp
differs.

## Eviction

The worker evicts bytecode from its own loader state after a compile
request, in the `release` hook of `withState`. It evicts the least
recently used modules beyond `--max-bytecode`, and the modules requested
through the instrumentation API.

The worker then sends the evicted modules as `EvictModules` to every
registered executor, one after the other, whether or not the executor
loaded them. This runs while the worker state is held, so other requests
wait until every executor has answered.

The executor unloads the modules it has loaded, and forgets them and the
loaded modules that depend on them, so a later request loads them again.
If unloading fails, the executor clears its whole record, as after a
failed load.

The worker logs a failed eviction at debug level and does not retry it.
Since requests are self-contained, an executor that missed an eviction
still answers later requests correctly. It only holds the memory longer.

## Output

The executor replaces its stdout and stderr with handles that call back
on every write (`Executor.CallbackHandle`). `Executor.Output` keeps a
registry of the threads that run a task, and attributes each write to the
task of the writing thread.

- Each complete line goes to the executor's `Events` stream as an
  `OutputEvent`, tagged with its task. The worker publishes it on its own
  `Events` stream as `ExecutorOutput`.
- Everything a task writes is also collected and returned in its result.
- Output of threads that run no task, such as threads the evaluated code
  forked, is published without a task.
- All output is copied to the original handles too, so the executor's
  real stdio still shows everything.
