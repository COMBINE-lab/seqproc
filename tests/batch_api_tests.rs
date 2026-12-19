//! Synchronized in-memory batch API tests (`BatchStream` and `BatchConsumer`).

use std::{
    collections::BTreeMap,
    fmt, fs,
    sync::{Arc, Mutex},
    thread,
};

use seqproc::{
    batch::{BatchConsumer, BatchStreamConfig, TransformedBatchView},
    error::{OutputTopologyError, SeqprocError},
    execute::{
        compile_geom_typed, run, run_with_batch_consumer, start_batch_stream, RunConfig,
        StatisticsLevel,
    },
    io_config::{InputLane, OutputTarget},
};
use tempfile::tempdir;

type FastqRecordMap = BTreeMap<String, (Vec<u8>, Vec<u8>)>;

const GEOMETRY: &str =
    "anchor = f[GTGA]\n1{b<bc>[4]<anchor>u<umi>[3]x:}2{r<bio>:}->1{<bc><umi>}2{<bio>}";

fn write_dataset(
    dir: &std::path::Path,
    valid: usize,
    invalid: usize,
) -> (std::path::PathBuf, std::path::PathBuf) {
    let total = valid + invalid;
    let mut r1 = String::with_capacity(total * 44);
    let mut r2 = String::with_capacity(total * 44);
    let bases = *b"ACGT";
    for idx in 0..valid {
        let b0 = bases[idx % 4] as char;
        let b1 = bases[(idx / 4) % 4] as char;
        let b2 = bases[(idx / 16) % 4] as char;
        let b3 = bases[(idx / 64) % 4] as char;
        let u0 = bases[(idx + 1) % 4] as char;
        let u1 = bases[(idx + 2) % 4] as char;
        let u2 = bases[(idx + 3) % 4] as char;
        r1.push_str(&format!(
            "@valid_{idx:05}\n{b0}{b1}{b2}{b3}GTGA{u0}{u1}{u2}AAA\n+\nIIIIIIIIIIIIII\n"
        ));
        r2.push_str(&format!(
            "@valid_{idx:05}\nCCCC{b0}{b1}{b2}{b3}GG\n+\nIIIIIIIIII\n"
        ));
    }
    for idx in 0..invalid {
        // Wrong anchor ("TTTT" instead of "GTGA") — rejected by seqproc.
        r1.push_str(&format!(
            "@bad_{idx:05}\nAAAATTTTCCCAAA\n+\nIIIIIIIIIIIIII\n"
        ));
        r2.push_str(&format!("@bad_{idx:05}\nGGGGGGGGGG\n+\nIIIIIIIIII\n"));
    }
    let p1 = dir.join("r1.fastq");
    let p2 = dir.join("r2.fastq");
    fs::write(&p1, r1).unwrap();
    fs::write(&p2, r2).unwrap();
    (p1, p2)
}

fn parse_fastq_map(path: &std::path::Path) -> FastqRecordMap {
    let text = fs::read_to_string(path).unwrap();
    let lines: Vec<&str> = text.lines().collect();
    assert_eq!(lines.len() % 4, 0);
    lines
        .as_chunks::<4>()
        .0
        .iter()
        .map(|chunk| {
            let name = chunk[0].strip_prefix('@').unwrap().to_owned();
            (
                name,
                (chunk[1].as_bytes().to_vec(), chunk[3].as_bytes().to_vec()),
            )
        })
        .collect()
}

fn file_backed_reference(
    dir: &std::path::Path,
    r1: &std::path::Path,
    r2: &std::path::Path,
) -> (FastqRecordMap, FastqRecordMap) {
    let out1 = dir.join("ref_out1.fastq");
    let out2 = dir.join("ref_out2.fastq");
    let config = RunConfig::new("unused")
        .with_input_lanes([InputLane::single(r1), InputLane::single(r2)])
        .with_outputs([
            OutputTarget::Path(out1.clone()),
            OutputTarget::Path(out2.clone()),
        ]);
    run(config, compile_geom_typed(GEOMETRY).unwrap()).unwrap();
    (parse_fastq_map(&out1), parse_fastq_map(&out2))
}

/// Multi-threaded `seqproc` streaming into `BatchStream` consumed concurrently
/// by 4 scoped threads borrowing non-`'static` stack state (matching how
/// `piscem-rs`'s `ScrnaProcessor<'a>` consumes batches).
#[test]
fn batch_stream_matches_file_backed_output_with_parallel_scoped_consumers() {
    const VALID: usize = 3_000;
    const INVALID: usize = 500;

    let directory = tempdir().unwrap();
    let (r1, r2) = write_dataset(directory.path(), VALID, INVALID);
    let (expected_r1, expected_r2) = file_backed_reference(directory.path(), &r1, &r2);
    assert_eq!(expected_r1.len(), VALID);

    let mut config =
        RunConfig::new("unused").with_input_lanes([InputLane::single(&r1), InputLane::single(&r2)]);
    config.threads = 4;
    config.batch_size = Some(256);
    config.statistics_level = StatisticsLevel::Basic;

    let stream = start_batch_stream(
        config,
        compile_geom_typed(GEOMETRY).unwrap(),
        BatchStreamConfig {
            capacity: 4,
            include_names: true,
            include_quals: true,
        },
    )
    .unwrap();
    assert_eq!(stream.output_arity(), 2);

    // Non-'static stack-owned accumulator shared across scoped consumer threads.
    let collected = Mutex::new(BTreeMap::<String, (Vec<u8>, Vec<u8>, Vec<u8>, Vec<u8>)>::new());
    thread::scope(|scope| {
        for _ in 0..4 {
            let stream_ref = &stream;
            let collected_ref = &collected;
            scope.spawn(move || {
                while let Some(batch) = stream_ref.next_batch() {
                    assert_eq!(batch.arity(), 2);
                    assert!(batch.has_names());
                    assert!(batch.has_quals());
                    let mut local = Vec::with_capacity(batch.len());
                    for idx in 0..batch.len() {
                        let name1 = std::str::from_utf8(batch.name(0, idx).unwrap())
                            .unwrap()
                            .to_owned();
                        let name2 = std::str::from_utf8(batch.name(1, idx).unwrap()).unwrap();
                        assert_eq!(name1, name2, "R1 and R2 lanes must stay synchronized");
                        local.push((
                            name1,
                            batch.seq(0, idx).to_vec(),
                            batch.qual(0, idx).unwrap().to_vec(),
                            batch.seq(1, idx).to_vec(),
                            batch.qual(1, idx).unwrap().to_vec(),
                        ));
                    }
                    stream_ref.recycle(batch);
                    let mut guard = collected_ref.lock().unwrap();
                    for (name, s1, q1, s2, q2) in local {
                        let prev = guard.insert(name, (s1, q1, s2, q2));
                        assert!(prev.is_none(), "duplicate fragment emitted");
                    }
                }
            });
        }
    });

    let report = stream.finish().unwrap();
    assert_eq!(report.output_topology, vec!["batch", "batch"]);
    let stats = report.statistics.expect("basic statistics requested");
    assert_eq!(stats.total_fragments, (VALID + INVALID) as u64);
    assert_eq!(stats.accepted_fragments, VALID as u64);
    assert_eq!(stats.rejected_fragments, INVALID as u64);

    let observed = collected.into_inner().unwrap();
    assert_eq!(observed.len(), VALID);
    for (name, (s1, q1, s2, q2)) in observed {
        assert_eq!((s1, q1), expected_r1[&name]);
        assert_eq!((s2, q2), expected_r2[&name]);
    }
}

/// Default `BatchStreamConfig` omits names and qualities to minimize memory
/// bandwidth for sequence-only consumers such as mappers.
#[test]
fn batch_stream_seq_only_omits_names_and_quals() {
    const VALID: usize = 512;
    let directory = tempdir().unwrap();
    let (r1, r2) = write_dataset(directory.path(), VALID, 64);
    let (expected_r1, expected_r2) = file_backed_reference(directory.path(), &r1, &r2);

    let mut config =
        RunConfig::new("unused").with_input_lanes([InputLane::single(&r1), InputLane::single(&r2)]);
    config.threads = 2;

    let stream = start_batch_stream(
        config,
        compile_geom_typed(GEOMETRY).unwrap(),
        BatchStreamConfig::default(),
    )
    .unwrap();

    let mut observed_pairs: Vec<(Vec<u8>, Vec<u8>)> = Vec::with_capacity(VALID);
    while let Some(batch) = stream.next_batch() {
        assert!(!batch.has_names());
        assert!(!batch.has_quals());
        assert!(batch.name(0, 0).is_none());
        assert!(batch.qual(0, 0).is_none());
        for (s1, s2) in batch.pair_seqs().expect("2-lane batch") {
            observed_pairs.push((s1.to_vec(), s2.to_vec()));
        }
        stream.recycle(batch);
    }
    stream.finish().unwrap();

    let mut expected_pairs: Vec<(Vec<u8>, Vec<u8>)> = expected_r1
        .iter()
        .map(|(name, (s1, _))| (s1.clone(), expected_r2[name].0.clone()))
        .collect();
    observed_pairs.sort();
    expected_pairs.sort();
    assert_eq!(observed_pairs, expected_pairs);
}

/// Stopping early (dropping or calling `finish` without draining) must wake
/// and stop the producer promptly without deadlocking on a full bounded queue.
#[test]
fn batch_stream_early_cancellation_and_drop_do_not_hang() {
    let directory = tempdir().unwrap();
    let (r1, r2) = write_dataset(directory.path(), 6_000, 0);

    // Case 1: pull one batch then drop immediately.
    let mut config =
        RunConfig::new("unused").with_input_lanes([InputLane::single(&r1), InputLane::single(&r2)]);
    config.threads = 2;
    config.batch_size = Some(64);
    let stream = start_batch_stream(
        config,
        compile_geom_typed(GEOMETRY).unwrap(),
        BatchStreamConfig {
            capacity: 1,
            ..BatchStreamConfig::default()
        },
    )
    .unwrap();
    let first = stream.next_batch().expect("at least one batch");
    assert!(!first.is_empty());
    drop(stream);

    // Case 2: cancel explicitly and call `finish`.
    let mut config2 =
        RunConfig::new("unused").with_input_lanes([InputLane::single(&r1), InputLane::single(&r2)]);
    config2.threads = 2;
    config2.batch_size = Some(64);
    let stream2 = start_batch_stream(
        config2,
        compile_geom_typed(GEOMETRY).unwrap(),
        BatchStreamConfig {
            capacity: 1,
            ..BatchStreamConfig::default()
        },
    )
    .unwrap();
    let _ = stream2.next_batch();
    stream2.cancel();
    // Producer either finished before seeing cancel or returned cancellation error.
    let _ = stream2.finish();
}

#[derive(Debug)]
struct ConsumerFailure(&'static str);

impl fmt::Display for ConsumerFailure {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.write_str(self.0)
    }
}

impl std::error::Error for ConsumerFailure {}

#[derive(Clone)]
struct RecordingConsumer {
    local: Vec<(String, Vec<u8>, Vec<u8>)>,
    shared: Arc<Mutex<FastqRecordMap>>,
    fail_on_batch: bool,
}

impl BatchConsumer for RecordingConsumer {
    type Error = ConsumerFailure;

    fn consume_batch(&mut self, batch: &TransformedBatchView<'_>) -> Result<(), Self::Error> {
        if self.fail_on_batch {
            return Err(ConsumerFailure("simulated consumer failure"));
        }
        for frag in batch.iter() {
            let (r1, r2) = frag.pair().map_err(|_| ConsumerFailure("bad pair"))?;
            let name = std::str::from_utf8(r1.name)
                .map_err(|_| ConsumerFailure("utf8"))?
                .to_owned();
            assert_eq!(r1.name, r2.name);
            self.local.push((name, r1.seq.to_vec(), r2.seq.to_vec()));
        }
        Ok(())
    }

    fn on_worker_finish(&mut self) -> Result<(), Self::Error> {
        let mut guard = self.shared.lock().unwrap();
        for (name, s1, s2) in self.local.drain(..) {
            let prev = guard.insert(name, (s1, s2));
            assert!(prev.is_none(), "duplicate fragment in fused consumer");
        }
        Ok(())
    }
}

/// Fused parallel `BatchConsumer` runs directly on `seqproc` worker threads
/// and flushes every worker clone via `on_worker_finish`.
#[test]
fn fused_batch_consumer_matches_file_backed_output_and_propagates_errors() {
    const VALID: usize = 2_000;
    const INVALID: usize = 200;

    let directory = tempdir().unwrap();
    let (r1, r2) = write_dataset(directory.path(), VALID, INVALID);
    let (expected_r1, expected_r2) = file_backed_reference(directory.path(), &r1, &r2);

    let shared = Arc::new(Mutex::new(BTreeMap::new()));
    let consumer = RecordingConsumer {
        local: Vec::new(),
        shared: Arc::clone(&shared),
        fail_on_batch: false,
    };

    let mut config =
        RunConfig::new("unused").with_input_lanes([InputLane::single(&r1), InputLane::single(&r2)]);
    config.threads = 4;
    config.statistics_level = StatisticsLevel::Basic;
    let report =
        run_with_batch_consumer(config, compile_geom_typed(GEOMETRY).unwrap(), consumer).unwrap();
    assert_eq!(report.output_topology, vec!["batch", "batch"]);
    let stats = report.statistics.unwrap();
    assert_eq!(stats.total_fragments, (VALID + INVALID) as u64);
    assert_eq!(stats.accepted_fragments, VALID as u64);
    assert_eq!(stats.rejected_fragments, INVALID as u64);

    let observed = shared.lock().unwrap();
    assert_eq!(observed.len(), VALID);
    for (name, (s1, s2)) in observed.iter() {
        assert_eq!(s1, &expected_r1[name].0);
        assert_eq!(s2, &expected_r2[name].0);
    }

    // Error propagation from a consumer batch callback.
    let failing = RecordingConsumer {
        local: Vec::new(),
        shared: Arc::new(Mutex::new(BTreeMap::new())),
        fail_on_batch: true,
    };
    let config_err =
        RunConfig::new("unused").with_input_lanes([InputLane::single(&r1), InputLane::single(&r2)]);
    let err = run_with_batch_consumer(config_err, compile_geom_typed(GEOMETRY).unwrap(), failing)
        .unwrap_err();
    assert!(matches!(err, SeqprocError::GraphExecution { .. }));
}

/// Batch API rejects conflicting primary FASTQ outputs and emits summaries
/// valid against schema 1.14.0 (including 4-lane arity > 3).
#[test]
fn batch_api_rejects_primary_output_conflict_and_validates_schema_1_14() {
    let directory = tempdir().unwrap();
    let (r1, r2) = write_dataset(directory.path(), 32, 0);

    let conflicting = RunConfig::new("unused")
        .with_input_lanes([InputLane::single(&r1), InputLane::single(&r2)])
        .with_outputs([
            OutputTarget::Path(directory.path().join("o1.fq")),
            OutputTarget::Path(directory.path().join("o2.fq")),
        ]);
    let err = start_batch_stream(
        conflicting,
        compile_geom_typed(GEOMETRY).unwrap(),
        BatchStreamConfig::default(),
    )
    .err()
    .expect("expected conflict error");
    assert!(matches!(
        err,
        SeqprocError::OutputTopology(OutputTopologyError::BatchOutputConflict)
    ));

    // Validate a 4-lane batch summary against schemas/seqproc-summary-1.14.0.schema.json.
    let geom4 = "1{r<a1>:}2{r<a2>:}3{r<a3>:}4{r<a4>:}";
    let mut cfg4 = RunConfig::new("unused").with_input_lanes([
        InputLane::single(&r1),
        InputLane::single(&r2),
        InputLane::single(&r1),
        InputLane::single(&r2),
    ]);
    cfg4.statistics_level = StatisticsLevel::Basic;
    let stream = start_batch_stream(
        cfg4,
        compile_geom_typed(geom4).unwrap(),
        BatchStreamConfig::default(),
    )
    .unwrap();
    assert_eq!(stream.output_arity(), 4);
    let mut total = 0usize;
    while let Some(batch) = stream.next_batch() {
        assert_eq!(batch.arity(), 4);
        total += batch.len();
        stream.recycle(batch);
    }
    let report = stream.finish().unwrap();
    assert_eq!(total, 32);
    let stats_json = serde_json::to_value(report.statistics.unwrap()).unwrap();
    let schema_text = include_str!("../schemas/seqproc-summary-1.14.0.schema.json");
    let schema_json: serde_json::Value = serde_json::from_str(schema_text).unwrap();
    let validator = jsonschema::validator_for(&schema_json).unwrap();
    if let Err(error) = validator.validate(&stats_json) {
        panic!("1.14.0 summary failed schema validation: {error}");
    }
}
