gRPC API
========

A ghc-worker serves the `Worker` service of `proto/worker.proto` on the Unix socket given to
`--serve`. The service has three methods.

| Method    | Request          | Response                     | Used by                |
| --------- | ---------------- | ---------------------------- | ---------------------- |
| `Execute` | `ExecuteCommand` | `ExecuteResponse`            | Buck2, for each action |
| `Api`     | `Encoded` (JSON) | `Encoded` (JSON)             | clients such as ghc-ui |
| `Events`  | `Empty`          | stream of `Encoded` (Binary) | clients such as ghc-ui |

buck-proxy, which Buck2 starts, serves the same service to Buck2 but only its `Execute`, which
it forwards to the ghc-worker for the request's `--worker-target-id`. It rejects `Api` and ends
`Events` at once, so a client such as ghc-ui connects to a ghc-worker's socket.

`Encoded` wraps a `payload` of bytes. What the bytes hold differs by method: JSON for `Api`,
`Data.Binary` for `Events`. The Haskell types are in `Types.Api`, shared by the worker and its
clients.

`Execute`
---------

One Buck2 action, in Buck2's protocol for persistent workers: `argv` and `env` are the
action's command line and environment, and the response carries its exit code and the
messages for Buck2 in `stderr`. buck-proxy forwards the response unchanged, but for prefixing
its `stderr` with `gRPC client error: `.

`Api`
-----

A control request. The payload is an `ApiRequest` as a JSON object whose `tag` names the
request, and the response's payload is an `ApiResponse`:

```json
{"tag": "TriggerTask", "trigger": {"target": TARGET, "task": {"tag": "Metadata"}}}
{"tag": "ApiSuccess", "payload": []}
{"tag": "ApiFailure", "message": "Cleaning not supported"}
```

A payload that doesn't decode gets an `ApiFailure` too.

| `tag`               | Fields     | What the worker does                      |
| ------------------- | ---------- | ----------------------------------------- |
| `TriggerTask`       | `trigger`  | Fails for every task, not supported yet   |
| `EvictBytecode`     | `target`   | Fails, not supported yet                  |
| `Clean`             | `target`   | Fails, not supported yet                  |
| `TerminateExecutor` | `executor` | Fails, not supported by this worker       |

A `trigger` is a `TaskTrigger`, `{"target": TARGET, "task": TASK}`. A task is one of
`{"tag": "Metadata"}`, `{"tag": "Build", "rebuild": BOOL}` and
`{"tag": "Execute", "executor": EXECUTOR}`. `Execute` runs the bytecode of the target's modules
that can be run. `executor` is `null` to run it in the worker, or the name of an executor, a
subprocess, to run it there.

A target is one of

* `{"tag": "TargetProject"}`, every unit of the build
* `{"tag": "TargetUnit", "name": UNIT}`, one unit
* `{"tag": "TargetModule", "key": {"unit": UNIT, "name": MODULE}}`, one module

A feature is the name of a `Feature` constructor in `Types.FeatureFlags`, such as
`FeatureInstrument`. Toggling it changes it for the requests that follow.

`Events`
--------

A stream of the worker's `Event`s, for clients that show a build as it runs. It needs the
`instrument` feature. Without it, the stream ends at once.

Each message's payload is one `Event` in `Data.Binary` encoding, so a client decodes it with
the worker's own `Types.Api`. The first message is a `Stats` with the worker's memory and CPU
time. After it come the events as they're published:

| Event            | When                                                       |
| ---------------- | ---------------------------------------------------------- |
| `CompileStart`   | A metadata or compile step starts for a target             |
| `CompileEnd`     | The step ends, with its exit code and messages             |
| `ExecutorUpdate` | An executor reports its process id, memory and tasks       |
| `ExecutorGone`   | An executor stopped or was terminated                      |
| `ExecutorOutput` | An executor writes a line to stdout or stderr              |
| `PhaseStart`     | A GHC phase starts for a target                            |
| `PhaseEnd`       | The phase ends, with its duration                          |
| `LogMessage`     | The worker logs a message at `--log-level-events` or above |
| `Stats`          | A request ends, with the worker's memory and CPU time      |

The steps of one request share its `requestId`. For an `Execute` task, `CompileStart`'s
`process` says whether it runs in an executor, and `CompileEnd` carries more:

* `result`, the value the executed function returned, as a string
* `maxMemory`, the most memory the task used
* `noMain`, true when the module has no `main` and was skipped. Executing a unit sends a
  `CompileEnd` for each of its modules, since whether one has a `main` is only known once its
  task has started, so a client can ignore these.

For other tasks, `process` and `noMain` are `False`, and `result` and `maxMemory` are
`Nothing`.

An `ExecutorOutput` carries the executor, the `stream` (`Stdout` or `Stderr`), the `line`
without its newline, and the `task`, the `requestId` of the task whose thread wrote it. The
`task` is `Nothing` for output of a thread that runs no task, such as a thread the evaluated
code forked or the executor's main thread.

Each client has a queue of its own, of at most 10000 events. When a client reads too slowly
and its queue is full, the events that follow are dropped for that client alone, until it
reads again.

`Executor`
----------

`proto/executor.proto` defines a second service, `Executor`, for the subprocesses that will
evaluate bytecode apart from the worker, the executors named in `Execute` and
`TerminateExecutor`. Nothing serves it yet.
