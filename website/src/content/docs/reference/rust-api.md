---
title: Rust API
description: Compile a geometry and execute it through RunConfig and RunReport.
---

The CLI is a thin client over the public execution API. The typed entry point
is `RunConfig` plus `run`, which returns a `RunReport` on success.

Internally, `run` finishes constructing the ANTISEQUENCE operation graph,
validates input/transform/output stage order, and freezes it as a structurally
immutable `CompiledGraph` before starting any reader, worker, or writer thread.
The current EFGDL compiler explicitly selects ANTISEQUENCE's compatibility
`MissingInputPolicy::Skip`; moving individual language operations to strict
`Error` or per-read `Reject` behavior will be a versioned semantic change.

```rust
use std::fs;
use std::path::PathBuf;

use antisequence::graph::ExecutionMode;
use seqproc::execute::{compile_geom_typed, run, RunConfig};
use seqproc::io_config::{InputLane, InputSource, OutputTarget};

let source = fs::read_to_string("protocol.geom")?;
let compiled = compile_geom_typed(&source)?;

let mut config = RunConfig::new("reads_R1.part1.fastq.gz").with_input_lanes([
    InputLane::new(["reads_R1.part1.fastq.gz", "reads_R1.part2.fastq.gz"]),
    InputLane::new(["reads_R2.part1.fastq.gz", "reads_R2.part2.fastq.gz"]),
]);
config.output1 = Some(PathBuf::from("processed_R1.fastq.gz"));
config.output2 = Some(PathBuf::from("processed_R2.fastq.gz"));
config.threads = 8;
config.execution_mode = ExecutionMode::Auto;
config.graph_optimization = true;
config.graph_optimization_passes.dead_label_elimination = true;
config.graph_optimization_passes.early_selective_filter_placement = true;
config.dynamic_batch_planning = true;
config.batch_memory_budget = 256 * 1024 * 1024;

let report = run(config, compiled)?;
println!("effective transform threads: {}", report.effective_threads);
# Ok::<(), Box<dyn std::error::Error>>(())
```

For streams, construct typed targets rather than using a sentinel path:

```rust
# use seqproc::execute::RunConfig;
# use seqproc::io_config::{InputLane, InputSource, OutputTarget};
let config = RunConfig::new("unused")
    .with_input_lanes([InputLane::single(InputSource::Stdin)])
    .with_outputs([OutputTarget::Stdout]);
```

Only configurations that contain a stream use the reader/writer-backed graph
nodes. Path-only configurations retain the existing optimized file operators.

### In-process streams

An embedding program can supply its own endpoints instead of paths or the
standard streams. `InputSource::reader` accepts any `Read + Send + 'static`
and `OutputTarget::writer` any `Write + Send + 'static`, and they can be mixed
freely with paths:

```rust
# use seqproc::execute::{compile_geom_typed, run, RunConfig};
# use seqproc::io_config::{InputLane, OutputTarget};
let compiled = compile_geom_typed("1{b<bc>[16]u<umi>[12]x:}2{r<bio>:} -> 1{<bc><umi>} 2{<bio>}")?;
let (barcode_reader, barcode_writer) = std::io::pipe()?;
let (bio_reader, bio_writer) = std::io::pipe()?;
// Hand `barcode_reader` and `bio_reader` to the consumer before calling `run`.
# drop((barcode_reader, bio_reader));
let config = RunConfig::new("unused")
    .with_input_lanes([
        InputLane::new(["reads_R1.part1.fastq.gz", "reads_R1.part2.fastq.gz"]),
        InputLane::new(["reads_R2.part1.fastq.gz", "reads_R2.part2.fastq.gz"]),
    ])
    .with_outputs([
        OutputTarget::writer(barcode_writer),
        OutputTarget::writer(bio_writer),
    ]);
let report = run(config, compiled)?;
# Ok::<(), Box<dyn std::error::Error>>(())
```

- `run` blocks until the input is exhausted, so a consumer of pipe-backed
  writers must already be reading on another thread or in another process.
- Writers receive uncompressed FASTQ. They are flushed and dropped before
  `run` returns, which is what signals end-of-file to a pipe consumer.
  Parallel gzip output modes are rejected for writer targets.
- Readers may carry plain or gzip FASTQ; compression is detected from the
  leading bytes, as for stdin. Like stdin, a reader must be the only shard in
  its lane, and accelerated gzip input is rejected.
- Stream handles are cloneable so `RunConfig` stays `Clone`, but each stream is
  single-use. Reusing one returns `InputTopologyError::ReaderAlreadyConsumed`
  or `OutputTopologyError::WriterAlreadyConsumed`.
- Output lanes of one fragment are written together, and order across
  fragments follows the usual rules: input order with one thread or
  `preserve_order`, otherwise unordered.

### Synchronized in-memory batches

When an embedding program wants transformed reads directly in memory — without
formatting or re-parsing FASTQ — `seqproc::batch` provides two parallel APIs:

- **`execute::start_batch_stream(config, compiled, BatchStreamConfig)`** returns
  a thread-safe `BatchStream`. Multiple downstream consumer threads (including
  scoped threads borrowing non-`'static` state) can pull lockstep-paired
  `TransformedBatch` values concurrently via `BatchStream::next_batch` and
  return them via `BatchStream::recycle` to reuse flat per-lane byte buffers.
  By default, only sequences are copied (`include_names = false`,
  `include_quals = false`).
- **`execute::run_with_batch_consumer(config, compiled, consumer)`** executes a
  `BatchConsumer` (`Clone + Send + 'static`) directly inside `seqproc`'s worker
  threads on zero-copy `TransformedBatchView` slices, calling
  `on_worker_finish` on every active worker clone before returning `RunReport`.

Both APIs require primary FASTQ outputs and demultiplexing to be unset on
`RunConfig` (conflicting settings return
`OutputTopologyError::BatchOutputConflict`). Unassigned outputs and statistics
remain supported.

`RunConfig::with_interleaved_input` supplies ordered physical shards whose
records alternate by logical lane. The compiled geometry determines arity;
callers do not repeat it in the run configuration.

`input_lanes` and `outputs` are bounded collections with a current public arity
of 1–8 (`MAX_INPUT_LANES`). The CLI has explicit flags through lane eight, but the Rust
API intentionally does not add `input3` fields; use a third `InputLane` and
`OutputTarget` instead.

## `RunConfig`

`RunConfig::new(input1)` selects conservative defaults:

- one transform thread;
- unordered output;
- automatic execution planning (currently the normal whole-graph path unless
  ordering requires a pipeline);
- conservative graph optimization;
- deterministic dynamic batch planning under a 256 MiB memory budget;
- gzip level 3;
- serial output compression;
- default `needletail` input decoding;
- statistics off.

`with_input_lanes` supplies ordered shards for each biological read lane.
`input1` and `input2` remain the one-path compatibility representation when
`input_lanes` is `None`. Fields are public for explicit configuration of output paths,
ordering, execution mode, graph optimization, pipeline input mode and bounds, gzip
backends, additional geometry arguments, demultiplexing, direct terminal
rendering, and statistics.

`batch_size`, `queue_capacity`, and `max_in_flight_batches` are optional exact
overrides. When they are absent and `dynamic_batch_planning` is enabled, the
planner selects those values from static run information. It never samples an
input stream. `batch_memory_budget` bounds estimated admitted batches and
declared codec buffers; the resulting plan is available through
`RunReport::execution_plan.batch_planning`.

If a compiled geometry transforms into two reads, both primary output paths are
required unless demultiplexing handles output routing.

## `RunReport`

The report describes effective execution choices even when statistics are off:

- effective threads and ordering;
- the compile-time optimization report, including pass-level node changes and
  opaque semantic barriers;
- the selected execution backend, graph-cost summary, effective bounds, and
  stable planner reason codes;
- selected pipeline and bounded-stage information, including whether direct
  terminal rendering was selected, when applicable;
- compression and decompression backends;
- optional `SeqprocStats` when collection was enabled.

Use these effective fields in logs rather than reconstructing runtime behavior
from requested options.

## Error handling

`compile_geom_typed` and `run` return `SeqprocError`. Its variants distinguish
source-located geometry lexing, parsing, and semantic diagnostics; resource
bindings; input and output topology; FASTQ parsing; execution planning; graph
construction, compilation, and execution; demultiplexing; I/O; and broken
pipes. Applications can match these variants directly without parsing display
text. `SeqprocError::exit_code` exposes the same broad status classes used by
the CLI.

The older `compile_geom` Chumsky-diagnostic form remains as a compatibility API.
Unit-returning `interpret*` wrappers are deprecated because they cannot return
structured failures.

The Rust API is still pre-1.0. Pin the exact seqproc and ANTISEQUENCE revisions
for applications that need API stability.
