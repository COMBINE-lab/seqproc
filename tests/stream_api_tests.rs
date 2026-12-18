//! Caller-supplied reader and writer endpoints for [`seqproc::execute::run`].

use std::{
    fs,
    io::{self, Cursor, Read, Write},
    sync::{Arc, Mutex},
    thread,
};

use seqproc::{
    error::{InputTopologyError, OutputTopologyError, SeqprocError},
    execute::{compile_geom_typed, run, RunConfig},
    io_config::{InputLane, InputSource, OutputTarget},
};
use tempfile::tempdir;

const GEOMETRY: &str = "1{b<bc>[4]u<umi>[3]r<rest>:}2{r<bio>:}->1{<bc><umi>}2{<bio>}";

const READ1: &str = "\
@frag1
AAAACCCGGG
+
IIIIIIIIII
@frag2
TTTTGGGACA
+
IIIIIIIIII
";

const READ2: &str = "\
@frag1
TTTTGGGGCC
+
IIIIIIIIII
@frag2
ACGTACGTAC
+
IIIIIIIIII
";

const INTERLEAVED: &str = "\
@frag1
AAAACCCGGG
+
IIIIIIIIII
@frag1
TTTTGGGGCC
+
IIIIIIIIII
@frag2
TTTTGGGACA
+
IIIIIIIIII
@frag2
ACGTACGTAC
+
IIIIIIIIII
";

/// An in-memory sink whose contents stay reachable after `run` drops it.
#[derive(Clone, Default)]
struct SharedBuffer(Arc<Mutex<Vec<u8>>>);

impl SharedBuffer {
    fn contents(&self) -> Vec<u8> {
        self.0.lock().unwrap().clone()
    }
}

impl Write for SharedBuffer {
    fn write(&mut self, buffer: &[u8]) -> io::Result<usize> {
        self.0.lock().unwrap().extend_from_slice(buffer);
        Ok(buffer.len())
    }

    fn flush(&mut self) -> io::Result<()> {
        Ok(())
    }
}

fn reader_lanes() -> [InputLane; 2] {
    [
        InputLane::single(InputSource::reader(Cursor::new(READ1))),
        InputLane::single(InputSource::reader(Cursor::new(READ2))),
    ]
}

/// The same geometry run file-to-file, as the reference for stream output.
fn file_backed_output() -> (Vec<u8>, Vec<u8>) {
    let directory = tempdir().unwrap();
    let read1 = directory.path().join("r1.fastq");
    let read2 = directory.path().join("r2.fastq");
    let out1 = directory.path().join("out1.fastq");
    let out2 = directory.path().join("out2.fastq");
    fs::write(&read1, READ1).unwrap();
    fs::write(&read2, READ2).unwrap();

    let config = RunConfig::new("unused")
        .with_input_lanes([InputLane::single(read1), InputLane::single(read2)])
        .with_outputs([
            OutputTarget::Path(out1.clone()),
            OutputTarget::Path(out2.clone()),
        ]);
    run(config, compile_geom_typed(GEOMETRY).unwrap()).unwrap();
    (fs::read(out1).unwrap(), fs::read(out2).unwrap())
}

#[test]
fn readers_and_writers_match_a_file_backed_run() {
    let (expected1, expected2) = file_backed_output();
    let expected1_text = String::from_utf8(expected1.clone()).unwrap();
    assert!(expected1_text.contains("\nAAAACCC\n"));
    assert!(expected1_text.contains("\nTTTTGGG\n"));
    assert!(String::from_utf8(expected2.clone())
        .unwrap()
        .contains("\nTTTTGGGGCC\n"));

    let sink1 = SharedBuffer::default();
    let sink2 = SharedBuffer::default();
    let config = RunConfig::new("unused")
        .with_input_lanes(reader_lanes())
        .with_outputs([
            OutputTarget::writer(sink1.clone()),
            OutputTarget::writer(sink2.clone()),
        ]);
    let report = run(config, compile_geom_typed(GEOMETRY).unwrap()).unwrap();

    assert_eq!(sink1.contents(), expected1);
    assert_eq!(sink2.contents(), expected2);
    assert_eq!(
        report.input_topology,
        vec![vec!["reader".to_owned()], vec!["reader".to_owned()]]
    );
    assert_eq!(report.output_topology, vec!["writer", "writer"]);
}

#[test]
fn interleaved_reader_matches_separate_lanes() {
    let (expected1, expected2) = file_backed_output();

    let sink1 = SharedBuffer::default();
    let sink2 = SharedBuffer::default();
    let config = RunConfig::new("unused")
        .with_interleaved_input([InputSource::reader(Cursor::new(INTERLEAVED))])
        .with_outputs([
            OutputTarget::writer(sink1.clone()),
            OutputTarget::writer(sink2.clone()),
        ]);
    run(config, compile_geom_typed(GEOMETRY).unwrap()).unwrap();

    assert_eq!(sink1.contents(), expected1);
    assert_eq!(sink2.contents(), expected2);
}

/// Path inputs streamed into pipes: the consumer sees end-of-file only if
/// `run` flushes and drops the caller's writers before returning.
#[test]
fn path_inputs_stream_into_pipes_that_close_when_the_run_ends() {
    let (expected1, expected2) = file_backed_output();

    let directory = tempdir().unwrap();
    let read1 = directory.path().join("r1.fastq");
    let read2 = directory.path().join("r2.fastq");
    fs::write(&read1, READ1).unwrap();
    fs::write(&read2, READ2).unwrap();

    let (mut pipe1_reader, pipe1_writer) = io::pipe().unwrap();
    let (mut pipe2_reader, pipe2_writer) = io::pipe().unwrap();
    let consumer1 = thread::spawn(move || {
        let mut bytes = Vec::new();
        pipe1_reader.read_to_end(&mut bytes).unwrap();
        bytes
    });
    let consumer2 = thread::spawn(move || {
        let mut bytes = Vec::new();
        pipe2_reader.read_to_end(&mut bytes).unwrap();
        bytes
    });

    let config = RunConfig::new("unused")
        .with_input_lanes([InputLane::single(read1), InputLane::single(read2)])
        .with_outputs([
            OutputTarget::writer(pipe1_writer),
            OutputTarget::writer(pipe2_writer),
        ]);
    run(config, compile_geom_typed(GEOMETRY).unwrap()).unwrap();

    assert_eq!(consumer1.join().unwrap(), expected1);
    assert_eq!(consumer2.join().unwrap(), expected2);
}

#[test]
fn a_consumed_reader_is_a_typed_error_on_reuse() {
    let config = RunConfig::new("unused")
        .with_input_lanes(reader_lanes())
        .with_outputs([
            OutputTarget::writer(SharedBuffer::default()),
            OutputTarget::writer(SharedBuffer::default()),
        ]);
    let reused = config.clone();
    run(config, compile_geom_typed(GEOMETRY).unwrap()).unwrap();

    assert!(matches!(
        run(reused, compile_geom_typed(GEOMETRY).unwrap()),
        Err(SeqprocError::InputTopology(
            InputTopologyError::ReaderAlreadyConsumed
        ))
    ));
}

#[test]
fn a_consumed_writer_is_a_typed_error_on_reuse() {
    let outputs = [
        OutputTarget::writer(SharedBuffer::default()),
        OutputTarget::writer(SharedBuffer::default()),
    ];
    let first = RunConfig::new("unused")
        .with_input_lanes(reader_lanes())
        .with_outputs(outputs.clone());
    run(first, compile_geom_typed(GEOMETRY).unwrap()).unwrap();

    let second = RunConfig::new("unused")
        .with_input_lanes(reader_lanes())
        .with_outputs(outputs);
    assert!(matches!(
        run(second, compile_geom_typed(GEOMETRY).unwrap()),
        Err(SeqprocError::OutputTopology(
            OutputTopologyError::WriterAlreadyConsumed
        ))
    ));
}

#[test]
fn reader_restrictions_are_typed_errors() {
    let mut accelerated = RunConfig::new("unused")
        .with_input_lanes(reader_lanes())
        .with_outputs([
            OutputTarget::writer(SharedBuffer::default()),
            OutputTarget::writer(SharedBuffer::default()),
        ]);
    accelerated.accelerated_gzip_input = true;
    assert!(matches!(
        run(accelerated, compile_geom_typed(GEOMETRY).unwrap()),
        Err(SeqprocError::InputTopology(
            InputTopologyError::AcceleratedGzipReader
        ))
    ));

    let sharded = RunConfig::new("unused")
        .with_input_lanes([InputLane {
            shards: vec![
                InputSource::reader(Cursor::new(READ1)),
                InputSource::reader(Cursor::new(READ1)),
            ],
        }])
        .with_outputs([OutputTarget::writer(SharedBuffer::default())]);
    assert!(matches!(
        run(sharded, compile_geom_typed("1{r:}").unwrap()),
        Err(SeqprocError::InputTopology(
            InputTopologyError::ReaderWithShards
        ))
    ));
}

#[test]
fn parallel_gzip_with_a_writer_is_a_typed_error() {
    let mut config = RunConfig::new("unused")
        .with_input_lanes(reader_lanes())
        .with_outputs([
            OutputTarget::writer(SharedBuffer::default()),
            OutputTarget::writer(SharedBuffer::default()),
        ]);
    config.parallel_gzip = true;
    assert!(matches!(
        run(config, compile_geom_typed(GEOMETRY).unwrap()),
        Err(SeqprocError::OutputTopology(
            OutputTopologyError::ParallelGzipWriter
        ))
    ));
}

fn generate_paired_fastq(count: usize) -> (String, String) {
    let mut r1 = String::with_capacity(count * 40);
    let mut r2 = String::with_capacity(count * 40);
    let bases = *b"ACGT";
    for idx in 0..count {
        let b0 = bases[idx % 4] as char;
        let b1 = bases[(idx / 4) % 4] as char;
        let b2 = bases[(idx / 16) % 4] as char;
        let b3 = bases[(idx / 64) % 4] as char;
        let u0 = bases[(idx + 1) % 4] as char;
        let u1 = bases[(idx + 2) % 4] as char;
        let u2 = bases[(idx + 3) % 4] as char;
        r1.push_str(&format!(
            "@frag_{idx:05}\n{b0}{b1}{b2}{b3}{u0}{u1}{u2}GGG\n+\nIIIIIIIIII\n"
        ));
        r2.push_str(&format!(
            "@frag_{idx:05}\nTTTT{b0}{b1}{b2}{b3}CC\n+\nIIIIIIIIII\n"
        ));
    }
    (r1, r2)
}

fn parse_fastq_records(bytes: &[u8]) -> Vec<(String, String)> {
    let text = std::str::from_utf8(bytes).unwrap();
    let lines: Vec<&str> = text.lines().collect();
    assert_eq!(lines.len() % 4, 0, "expected complete 4-line FASTQ records");
    lines
        .as_chunks::<4>()
        .0
        .iter()
        .map(|chunk| (chunk[0].to_owned(), chunk[1].to_owned()))
        .collect()
}

/// If a downstream pipe consumer dies early, `run` must surface a graph
/// execution error (never hang, and never misclassify as `StdoutBrokenPipe`).
#[test]
fn early_closed_pipe_consumer_returns_execution_error() {
    let (r1_text, r2_text) = generate_paired_fastq(4_000);
    let directory = tempdir().unwrap();
    let read1 = directory.path().join("r1.fastq");
    let read2 = directory.path().join("r2.fastq");
    fs::write(&read1, &r1_text).unwrap();
    fs::write(&read2, &r2_text).unwrap();

    let (pipe1_reader, pipe1_writer) = io::pipe().unwrap();
    let (pipe2_reader, pipe2_writer) = io::pipe().unwrap();
    // Close both read ends before running so writes immediately hit EPIPE.
    drop(pipe1_reader);
    drop(pipe2_reader);

    let config = RunConfig::new("unused")
        .with_input_lanes([InputLane::single(read1), InputLane::single(read2)])
        .with_outputs([
            OutputTarget::writer(pipe1_writer),
            OutputTarget::writer(pipe2_writer),
        ]);
    let err = run(config, compile_geom_typed(GEOMETRY).unwrap()).unwrap_err();
    assert!(
        matches!(err, SeqprocError::GraphExecution { .. }),
        "expected GraphExecution on broken pipe writer, got: {err:?}"
    );
}

/// Multi-threaded path inputs streaming into pipes must preserve R1/R2 pairing
/// and emit the exact set of transformed fragments.
#[test]
fn multithreaded_path_inputs_stream_into_pipes() {
    use std::collections::BTreeMap;

    const N: usize = 4_000;
    let (r1_text, r2_text) = generate_paired_fastq(N);
    let directory = tempdir().unwrap();
    let read1 = directory.path().join("r1.fastq");
    let read2 = directory.path().join("r2.fastq");
    fs::write(&read1, &r1_text).unwrap();
    fs::write(&read2, &r2_text).unwrap();

    let (mut pipe1_reader, pipe1_writer) = io::pipe().unwrap();
    let (mut pipe2_reader, pipe2_writer) = io::pipe().unwrap();
    let consumer1 = thread::spawn(move || {
        let mut bytes = Vec::new();
        pipe1_reader.read_to_end(&mut bytes).unwrap();
        bytes
    });
    let consumer2 = thread::spawn(move || {
        let mut bytes = Vec::new();
        pipe2_reader.read_to_end(&mut bytes).unwrap();
        bytes
    });

    let mut config = RunConfig::new("unused")
        .with_input_lanes([InputLane::single(read1), InputLane::single(read2)])
        .with_outputs([
            OutputTarget::writer(pipe1_writer),
            OutputTarget::writer(pipe2_writer),
        ]);
    config.threads = 4;
    config.statistics_level = seqproc::execute::StatisticsLevel::Basic;
    let report = run(config, compile_geom_typed(GEOMETRY).unwrap()).unwrap();

    let out1 = parse_fastq_records(&consumer1.join().unwrap());
    let out2 = parse_fastq_records(&consumer2.join().unwrap());
    assert_eq!(out1.len(), N);
    assert_eq!(out2.len(), N);

    let mut observed = BTreeMap::new();
    for ((h1, s1), (h2, s2)) in out1.into_iter().zip(out2) {
        assert_eq!(h1, h2, "R1 and R2 headers must stay paired across threads");
        assert_eq!(s1.len(), 7);
        assert_eq!(s2.len(), 10);
        observed.insert(h1, (s1, s2));
    }
    assert_eq!(observed.len(), N);

    let stats = report.statistics.expect("basic statistics requested");
    assert_eq!(stats.total_fragments, N as u64);
    assert_eq!(stats.accepted_fragments, N as u64);
    assert_eq!(stats.rejected_fragments, 0);
}
