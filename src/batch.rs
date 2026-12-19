//! Synchronized in-memory batch API for embedding `seqproc` in downstream
//! multi-threaded consumers (such as read mappers).
//!
//! Two complementary entry points are provided without formatting or re-parsing
//! FASTQ bytes:
//!
//! 1. **Pull stream ([`crate::execute::start_batch_stream`])**: `seqproc` runs
//!    its input and transform graph on background threads and delivers owned,
//!    lockstep-paired [`TransformedBatch`] values through a bounded MPMC
//!    [`BatchStream`]. Any number of downstream consumer threads (including
//!    scoped threads borrowing non-`'static` state) can pull batches in parallel
//!    via [`BatchStream::next_batch`] and return them with
//!    [`BatchStream::recycle`] to reuse heap buffers.
//! 2. **Fused parallel consumer ([`crate::execute::run_with_batch_consumer`])**:
//!    a [`BatchConsumer`] (`Clone + Send + 'static`) executes directly inside
//!    `seqproc`'s worker threads on zero-copy [`TransformedBatchView`] slices,
//!    sharing one unified thread pool with no cross-thread batch hand-off.

use std::{
    collections::{HashMap, VecDeque},
    sync::{
        atomic::{AtomicU8, AtomicUsize, Ordering},
        Arc, Condvar, Mutex, PoisonError,
    },
    thread::{self, ThreadId},
};

use antisequence::{
    errors::{Error as AntiseqError, Name, NameError, Result as AntiseqResult},
    expr::LabelOrAttr,
    graph::{CostClass, GraphNode, MutationKind, NodeStage, RejectionBehavior, StatisticsLevel},
    trace::Trace,
    Read, StrType,
};

use crate::{
    error::{SeqprocError, SeqprocResult},
    execute::RunReport,
};

/// Borrowed slices for one FASTQ record within a synchronized batch.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct RecordRef<'a> {
    pub name: &'a [u8],
    pub seq: &'a [u8],
    pub qual: &'a [u8],
}

/// Borrowed view of one accepted fragment across all output lanes inside a
/// [`TransformedBatchView`].
#[derive(Clone, Copy)]
pub struct FragmentRef<'a> {
    read: &'a Read,
    arity: usize,
}

impl<'a> FragmentRef<'a> {
    /// Number of output lanes emitted for this fragment.
    #[inline]
    pub fn arity(&self) -> usize {
        self.arity
    }

    /// Borrow the full `(name, seq, qual)` record for 0-based output `lane`.
    #[inline]
    pub fn lane(&self, lane: usize) -> SeqprocResult<RecordRef<'a>> {
        if lane >= self.arity {
            return Err(missing_lane_error(lane, self.arity));
        }
        let lane_idx = (lane + 1) as u8;
        let name = self
            .read
            .str_mappings(StrType::Name(lane_idx))
            .map(|m| m.string())
            .ok_or_else(|| missing_str_type_error(StrType::Name(lane_idx), self.read))?;
        let seq_map = self
            .read
            .str_mappings(StrType::Seq(lane_idx))
            .ok_or_else(|| missing_str_type_error(StrType::Seq(lane_idx), self.read))?;
        let qual = seq_map
            .qual()
            .ok_or_else(|| missing_str_type_error(StrType::Seq(lane_idx), self.read))?;
        Ok(RecordRef {
            name,
            seq: seq_map.string(),
            qual,
        })
    }

    /// Borrow only the sequence bytes for 0-based output `lane`.
    #[inline]
    pub fn seq(&self, lane: usize) -> SeqprocResult<&'a [u8]> {
        if lane >= self.arity {
            return Err(missing_lane_error(lane, self.arity));
        }
        let lane_idx = (lane + 1) as u8;
        self.read
            .str_mappings(StrType::Seq(lane_idx))
            .map(|m| m.string())
            .ok_or_else(|| missing_str_type_error(StrType::Seq(lane_idx), self.read))
    }

    /// Borrow paired-end `(lane 0, lane 1)` records when `arity() == 2`.
    #[inline]
    pub fn pair(&self) -> SeqprocResult<(RecordRef<'a>, RecordRef<'a>)> {
        if self.arity != 2 {
            return Err(missing_lane_error(1, self.arity));
        }
        Ok((self.lane(0)?, self.lane(1)?))
    }

    /// Borrow paired-end `(lane 0 seq, lane 1 seq)` slices when `arity() == 2`.
    #[inline]
    pub fn pair_seqs(&self) -> SeqprocResult<(&'a [u8], &'a [u8])> {
        if self.arity != 2 {
            return Err(missing_lane_error(1, self.arity));
        }
        Ok((self.seq(0)?, self.seq(1)?))
    }
}

/// Zero-copy borrowed batch of synchronized fragments handed to a
/// [`BatchConsumer`] on a `seqproc` worker thread.
pub struct TransformedBatchView<'a> {
    reads: &'a [Read],
    arity: usize,
}

impl<'a> TransformedBatchView<'a> {
    #[inline]
    pub fn len(&self) -> usize {
        self.reads.len()
    }

    #[inline]
    pub fn is_empty(&self) -> bool {
        self.reads.is_empty()
    }

    #[inline]
    pub fn arity(&self) -> usize {
        self.arity
    }

    #[inline]
    pub fn get(&self, index: usize) -> Option<FragmentRef<'a>> {
        self.reads.get(index).map(|read| FragmentRef {
            read,
            arity: self.arity,
        })
    }

    #[inline]
    pub fn iter(&self) -> impl ExactSizeIterator<Item = FragmentRef<'a>> + '_ {
        let arity = self.arity;
        self.reads
            .iter()
            .map(move |read| FragmentRef { read, arity })
    }
}

/// Thread-local consumer executed in parallel on `seqproc` worker threads.
///
/// One clone is created lazily per worker thread that processes at least one
/// non-empty batch. Before [`crate::execute::run_with_batch_consumer`] returns
/// `Ok`, [`on_worker_finish`](Self::on_worker_finish) is called once on every
/// active worker clone so thread-local buffers can be flushed.
pub trait BatchConsumer: Clone + Send + 'static {
    type Error: std::error::Error + Send + Sync + 'static;

    /// Consume one synchronized batch of accepted fragments.
    fn consume_batch(&mut self, batch: &TransformedBatchView<'_>) -> Result<(), Self::Error>;

    /// Flush per-worker state after all batches have been consumed.
    fn on_worker_finish(&mut self) -> Result<(), Self::Error> {
        Ok(())
    }
}

#[derive(Debug, Clone)]
struct LaneBuffer {
    seqs: Vec<u8>,
    seq_offsets: Vec<usize>,
    names: Vec<u8>,
    name_offsets: Vec<usize>,
    quals: Vec<u8>,
    qual_offsets: Vec<usize>,
}

impl LaneBuffer {
    fn new() -> Self {
        Self {
            seqs: Vec::new(),
            seq_offsets: vec![0],
            names: Vec::new(),
            name_offsets: vec![0],
            quals: Vec::new(),
            qual_offsets: vec![0],
        }
    }

    fn clear(&mut self) {
        self.seqs.clear();
        self.seq_offsets.clear();
        self.seq_offsets.push(0);
        self.names.clear();
        self.name_offsets.clear();
        self.name_offsets.push(0);
        self.quals.clear();
        self.qual_offsets.clear();
        self.qual_offsets.push(0);
    }

    fn reserve_fragments(&mut self, count: usize, include_names: bool, include_quals: bool) {
        self.seq_offsets.reserve(count);
        if include_names {
            self.name_offsets.reserve(count);
        }
        if include_quals {
            self.qual_offsets.reserve(count);
        }
    }

    #[inline]
    fn push_seq(&mut self, seq: &[u8]) {
        self.seqs.extend_from_slice(seq);
        self.seq_offsets.push(self.seqs.len());
    }

    #[inline]
    fn push_name(&mut self, name: &[u8]) {
        self.names.extend_from_slice(name);
        self.name_offsets.push(self.names.len());
    }

    #[inline]
    fn push_qual(&mut self, qual: &[u8]) {
        self.quals.extend_from_slice(qual);
        self.qual_offsets.push(self.quals.len());
    }

    #[inline]
    fn seq(&self, index: usize) -> &[u8] {
        let start = self.seq_offsets[index];
        let end = self.seq_offsets[index + 1];
        &self.seqs[start..end]
    }

    #[inline]
    fn name(&self, index: usize) -> &[u8] {
        let start = self.name_offsets[index];
        let end = self.name_offsets[index + 1];
        &self.names[start..end]
    }

    #[inline]
    fn qual(&self, index: usize) -> &[u8] {
        let start = self.qual_offsets[index];
        let end = self.qual_offsets[index + 1];
        &self.quals[start..end]
    }
}

/// Owned, lockstep-paired batch of transformed fragments across all output
/// lanes.
///
/// Each lane's sequences (and optionally names and quality strings) are packed
/// into contiguous byte buffers for cache-friendly parallel consumption. After
/// processing a batch, return it to [`BatchStream::recycle`] to reuse its
/// underlying allocations.
#[derive(Debug, Clone)]
pub struct TransformedBatch {
    len: usize,
    include_names: bool,
    include_quals: bool,
    lanes: Vec<LaneBuffer>,
}

impl TransformedBatch {
    fn new(arity: usize, include_names: bool, include_quals: bool) -> Self {
        Self {
            len: 0,
            include_names,
            include_quals,
            lanes: (0..arity).map(|_| LaneBuffer::new()).collect(),
        }
    }

    fn reset(&mut self, arity: usize, include_names: bool, include_quals: bool) {
        self.len = 0;
        self.include_names = include_names;
        self.include_quals = include_quals;
        self.lanes.resize_with(arity, LaneBuffer::new);
        for lane in &mut self.lanes {
            lane.clear();
        }
    }

    /// Number of fragments in this batch.
    #[inline]
    pub fn len(&self) -> usize {
        self.len
    }

    #[inline]
    pub fn is_empty(&self) -> bool {
        self.len == 0
    }

    /// Number of output lanes in this batch.
    #[inline]
    pub fn arity(&self) -> usize {
        self.lanes.len()
    }

    /// Whether record names were copied into this batch.
    #[inline]
    pub fn has_names(&self) -> bool {
        self.include_names
    }

    /// Whether quality strings were copied into this batch.
    #[inline]
    pub fn has_quals(&self) -> bool {
        self.include_quals
    }

    /// Borrow the sequence bytes for 0-based `lane` and fragment `index`.
    ///
    /// # Panics
    /// Panics if `lane >= self.arity()` or `index >= self.len()`.
    #[inline]
    pub fn seq(&self, lane: usize, index: usize) -> &[u8] {
        self.lanes[lane].seq(index)
    }

    /// Borrow the record name for 0-based `lane` and fragment `index`, if
    /// [`BatchStreamConfig::include_names`] was enabled.
    #[inline]
    pub fn name(&self, lane: usize, index: usize) -> Option<&[u8]> {
        self.include_names.then(|| self.lanes[lane].name(index))
    }

    /// Borrow the quality bytes for 0-based `lane` and fragment `index`, if
    /// [`BatchStreamConfig::include_quals`] was enabled.
    #[inline]
    pub fn qual(&self, lane: usize, index: usize) -> Option<&[u8]> {
        self.include_quals.then(|| self.lanes[lane].qual(index))
    }

    /// Iterate over all sequence slices in 0-based `lane`.
    #[inline]
    pub fn lane_seqs(&self, lane: usize) -> impl ExactSizeIterator<Item = &[u8]> + '_ {
        let buf = &self.lanes[lane];
        (0..self.len).map(move |idx| buf.seq(idx))
    }

    /// Iterate over paired `(lane 0 seq, lane 1 seq)` slices when `arity() == 2`.
    #[inline]
    pub fn pair_seqs(&self) -> Option<impl ExactSizeIterator<Item = (&[u8], &[u8])> + '_> {
        if self.lanes.len() != 2 {
            return None;
        }
        let r1 = &self.lanes[0];
        let r2 = &self.lanes[1];
        Some((0..self.len).map(move |idx| (r1.seq(idx), r2.seq(idx))))
    }
}

/// Configuration for [`crate::execute::start_batch_stream`].
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct BatchStreamConfig {
    /// Maximum number of filled batches buffered between `seqproc` producers
    /// and downstream consumer threads before backpressure applies. Values
    /// below `1` are clamped to `1`.
    pub capacity: usize,
    /// Copy FASTQ record headers into each [`TransformedBatch`] (default:
    /// `false`).
    pub include_names: bool,
    /// Copy FASTQ quality strings into each [`TransformedBatch`] (default:
    /// `false`).
    pub include_quals: bool,
}

impl Default for BatchStreamConfig {
    fn default() -> Self {
        Self {
            capacity: 8,
            include_names: false,
            include_quals: false,
        }
    }
}

struct QueueState {
    ready: VecDeque<TransformedBatch>,
    recycled: Vec<TransformedBatch>,
    closed: bool,
    cancelled: bool,
}

pub(crate) struct BatchQueue {
    capacity: usize,
    state: Mutex<QueueState>,
    not_empty: Condvar,
    not_full: Condvar,
}

impl BatchQueue {
    pub(crate) fn new(capacity: usize) -> Self {
        let capacity = capacity.max(1);
        Self {
            capacity,
            state: Mutex::new(QueueState {
                ready: VecDeque::with_capacity(capacity),
                recycled: Vec::with_capacity(capacity),
                closed: false,
                cancelled: false,
            }),
            not_empty: Condvar::new(),
            not_full: Condvar::new(),
        }
    }

    fn take_recycled(
        &self,
        arity: usize,
        include_names: bool,
        include_quals: bool,
    ) -> TransformedBatch {
        let mut guard = self.state.lock().unwrap_or_else(PoisonError::into_inner);
        if let Some(mut batch) = guard.recycled.pop() {
            batch.reset(arity, include_names, include_quals);
            batch
        } else {
            TransformedBatch::new(arity, include_names, include_quals)
        }
    }

    fn push(&self, batch: TransformedBatch) -> bool {
        let mut guard = self.state.lock().unwrap_or_else(PoisonError::into_inner);
        while guard.ready.len() >= self.capacity && !guard.cancelled {
            guard = self
                .not_full
                .wait(guard)
                .unwrap_or_else(PoisonError::into_inner);
        }
        if guard.cancelled {
            return false;
        }
        guard.ready.push_back(batch);
        self.not_empty.notify_one();
        true
    }

    fn pop(&self) -> Option<TransformedBatch> {
        let mut guard = self.state.lock().unwrap_or_else(PoisonError::into_inner);
        loop {
            if let Some(batch) = guard.ready.pop_front() {
                self.not_full.notify_one();
                return Some(batch);
            }
            if guard.closed || guard.cancelled {
                return None;
            }
            guard = self
                .not_empty
                .wait(guard)
                .unwrap_or_else(PoisonError::into_inner);
        }
    }

    fn recycle(&self, mut batch: TransformedBatch) {
        let mut guard = self.state.lock().unwrap_or_else(PoisonError::into_inner);
        if guard.closed
            || guard.cancelled
            || guard.recycled.len() >= self.capacity.saturating_mul(2)
        {
            return;
        }
        batch.len = 0;
        for lane in &mut batch.lanes {
            lane.clear();
        }
        guard.recycled.push(batch);
    }

    pub(crate) fn close(&self) {
        let mut guard = self.state.lock().unwrap_or_else(PoisonError::into_inner);
        guard.closed = true;
        self.not_empty.notify_all();
    }

    pub(crate) fn cancel(&self) {
        let mut guard = self.state.lock().unwrap_or_else(PoisonError::into_inner);
        guard.cancelled = true;
        guard.ready.clear();
        guard.recycled.clear();
        self.not_empty.notify_all();
        self.not_full.notify_all();
    }

    fn is_closed(&self) -> bool {
        self.state
            .lock()
            .unwrap_or_else(PoisonError::into_inner)
            .closed
    }
}

/// Thread-safe handle to a running background `seqproc` pipeline producing
/// synchronized [`TransformedBatch`]es.
///
/// Multiple consumer threads may share `&BatchStream` (for example inside
/// [`std::thread::scope`]) and call [`next_batch`](Self::next_batch) in
/// parallel. Dropping `BatchStream` without calling [`finish`](Self::finish)
/// cancels the producer and joins its driver thread cleanly.
pub struct BatchStream {
    queue: Arc<BatchQueue>,
    output_arity: usize,
    handle: Option<thread::JoinHandle<SeqprocResult<RunReport>>>,
}

impl BatchStream {
    pub(crate) fn new(
        queue: Arc<BatchQueue>,
        output_arity: usize,
        handle: thread::JoinHandle<SeqprocResult<RunReport>>,
    ) -> Self {
        Self {
            queue,
            output_arity,
            handle: Some(handle),
        }
    }

    /// Number of output lanes in every batch produced by this stream.
    #[inline]
    pub fn output_arity(&self) -> usize {
        self.output_arity
    }

    /// Pull the next synchronized batch. Safe to call concurrently from
    /// multiple consumer threads. Returns `None` once all batches have been
    /// delivered or the stream has been cancelled.
    pub fn next_batch(&self) -> Option<TransformedBatch> {
        self.queue.pop()
    }

    /// Return a consumed batch so its byte buffers can be reused by `seqproc`.
    pub fn recycle(&self, batch: TransformedBatch) {
        self.queue.recycle(batch);
    }

    /// Request early cancellation of the producer and wake any blocked threads.
    pub fn cancel(&self) {
        self.queue.cancel();
    }

    /// Wait for the producer to finish and return its [`RunReport`].
    ///
    /// If consumers stopped before draining the stream to completion, this
    /// cancels the producer before joining so it cannot block on a full queue.
    pub fn finish(mut self) -> SeqprocResult<RunReport> {
        if !self.queue.is_closed() {
            self.queue.cancel();
        }
        let Some(handle) = self.handle.take() else {
            return Err(SeqprocError::GraphExecution {
                source: AntiseqError::GraphExecution(
                    "batch stream producer handle already joined".to_owned(),
                ),
            });
        };
        match handle.join() {
            Ok(result) => result,
            Err(payload) => {
                let message = payload
                    .downcast_ref::<&str>()
                    .map(|s| (*s).to_owned())
                    .or_else(|| payload.downcast_ref::<String>().cloned())
                    .unwrap_or_else(|| "batch stream producer panicked".to_owned());
                Err(SeqprocError::GraphExecution {
                    source: AntiseqError::GraphExecution(message),
                })
            }
        }
    }
}

impl Drop for BatchStream {
    fn drop(&mut self) {
        self.queue.cancel();
        if let Some(handle) = self.handle.take() {
            let _ = handle.join();
        }
    }
}

pub(crate) struct BatchConsumerNode<C: BatchConsumer> {
    prototype: Mutex<C>,
    arity: usize,
    workers: Mutex<HashMap<ThreadId, Arc<Mutex<C>>>>,
    statistics_level: AtomicU8,
    emitted_reads: AtomicUsize,
}

impl<C: BatchConsumer> BatchConsumerNode<C> {
    pub(crate) fn new(prototype: C, arity: usize) -> Self {
        Self {
            prototype: Mutex::new(prototype),
            arity,
            workers: Mutex::new(HashMap::new()),
            statistics_level: AtomicU8::new(StatisticsLevel::Off as u8),
            emitted_reads: AtomicUsize::new(0),
        }
    }

    fn worker_for_current_thread(&self) -> Arc<Mutex<C>> {
        let tid = thread::current().id();
        let mut map = self.workers.lock().unwrap_or_else(PoisonError::into_inner);
        Arc::clone(map.entry(tid).or_insert_with(|| {
            let cloned = self
                .prototype
                .lock()
                .unwrap_or_else(PoisonError::into_inner)
                .clone();
            Arc::new(Mutex::new(cloned))
        }))
    }
}

impl<C: BatchConsumer, T: Trace> GraphNode<T> for BatchConsumerNode<C> {
    fn stage(&self) -> NodeStage {
        NodeStage::Output
    }

    fn produced_names(&self) -> Option<&[LabelOrAttr]> {
        Some(&[])
    }

    fn effects_are_complete(&self) -> bool {
        true
    }

    fn mutation_kind(&self) -> MutationKind {
        MutationKind::None
    }

    fn rejection_behavior(&self) -> RejectionBehavior {
        RejectionBehavior::Never
    }

    fn cost_class(&self) -> CostClass {
        CostClass::Io
    }

    fn required_names(&self) -> &[LabelOrAttr] {
        &[]
    }

    fn name(&self) -> &'static str {
        "BatchConsumerOp"
    }

    fn set_statistics_level(&self, level: StatisticsLevel) {
        self.statistics_level.store(level as u8, Ordering::Relaxed);
    }

    fn emitted_reads(&self) -> Option<usize> {
        (self.statistics_level.load(Ordering::Relaxed) != StatisticsLevel::Off as u8)
            .then(|| self.emitted_reads.load(Ordering::Relaxed))
    }

    fn run_inner(&self, reads: Vec<Read>) -> AntiseqResult<(Option<Vec<Read>>, bool)> {
        if reads.is_empty() {
            return Ok((Some(reads), false));
        }
        let view = TransformedBatchView {
            reads: &reads,
            arity: self.arity,
        };
        let worker = self.worker_for_current_thread();
        let mut consumer = worker.lock().unwrap_or_else(PoisonError::into_inner);
        consumer
            .consume_batch(&view)
            .map_err(|err| AntiseqError::GraphExecution(err.to_string()))?;
        if self.statistics_level.load(Ordering::Relaxed) != StatisticsLevel::Off as u8 {
            self.emitted_reads.fetch_add(reads.len(), Ordering::Relaxed);
        }
        Ok((Some(reads), false))
    }

    fn finish(&self) -> AntiseqResult<()> {
        let workers: Vec<Arc<Mutex<C>>> = {
            let map = self.workers.lock().unwrap_or_else(PoisonError::into_inner);
            map.values().cloned().collect()
        };
        let mut failures = Vec::new();
        for worker in workers {
            let mut consumer = worker.lock().unwrap_or_else(PoisonError::into_inner);
            if let Err(err) = consumer.on_worker_finish() {
                failures.push(AntiseqError::GraphExecution(err.to_string()));
            }
        }
        if failures.is_empty() {
            Ok(())
        } else {
            let summary = failures
                .iter()
                .map(ToString::to_string)
                .collect::<Vec<_>>()
                .join("; ");
            Err(AntiseqError::WorkerFailures {
                summary,
                errors: failures,
            })
        }
    }

    fn finish_existing(&self) -> AntiseqResult<()> {
        Ok(())
    }
}

pub(crate) struct BatchStreamNode {
    queue: Arc<BatchQueue>,
    arity: usize,
    include_names: bool,
    include_quals: bool,
    statistics_level: AtomicU8,
    emitted_reads: AtomicUsize,
}

impl BatchStreamNode {
    pub(crate) fn new(queue: Arc<BatchQueue>, arity: usize, config: BatchStreamConfig) -> Self {
        Self {
            queue,
            arity,
            include_names: config.include_names,
            include_quals: config.include_quals,
            statistics_level: AtomicU8::new(StatisticsLevel::Off as u8),
            emitted_reads: AtomicUsize::new(0),
        }
    }
}

impl<T: Trace> GraphNode<T> for BatchStreamNode {
    fn stage(&self) -> NodeStage {
        NodeStage::Output
    }

    fn produced_names(&self) -> Option<&[LabelOrAttr]> {
        Some(&[])
    }

    fn effects_are_complete(&self) -> bool {
        true
    }

    fn mutation_kind(&self) -> MutationKind {
        MutationKind::None
    }

    fn rejection_behavior(&self) -> RejectionBehavior {
        RejectionBehavior::Never
    }

    fn cost_class(&self) -> CostClass {
        CostClass::Io
    }

    fn required_names(&self) -> &[LabelOrAttr] {
        &[]
    }

    fn name(&self) -> &'static str {
        "BatchStreamOp"
    }

    fn set_statistics_level(&self, level: StatisticsLevel) {
        self.statistics_level.store(level as u8, Ordering::Relaxed);
    }

    fn emitted_reads(&self) -> Option<usize> {
        (self.statistics_level.load(Ordering::Relaxed) != StatisticsLevel::Off as u8)
            .then(|| self.emitted_reads.load(Ordering::Relaxed))
    }

    fn run_inner(&self, reads: Vec<Read>) -> AntiseqResult<(Option<Vec<Read>>, bool)> {
        if reads.is_empty() {
            return Ok((Some(reads), false));
        }
        let mut batch =
            self.queue
                .take_recycled(self.arity, self.include_names, self.include_quals);
        for lane in &mut batch.lanes {
            lane.reserve_fragments(reads.len(), self.include_names, self.include_quals);
        }
        for read in &reads {
            for (lane, lane_buf) in batch.lanes.iter_mut().take(self.arity).enumerate() {
                let lane_idx = (lane + 1) as u8;
                let seq_map = read.str_mappings(StrType::Seq(lane_idx)).ok_or_else(|| {
                    AntiseqError::NameError {
                        source: NameError::NotInRead(Name::StrType(StrType::Seq(lane_idx))),
                        read: read.clone(),
                        context: "BatchStreamOp",
                    }
                })?;
                lane_buf.push_seq(seq_map.string());
                if self.include_names {
                    let name_map = read.str_mappings(StrType::Name(lane_idx)).ok_or_else(|| {
                        AntiseqError::NameError {
                            source: NameError::NotInRead(Name::StrType(StrType::Name(lane_idx))),
                            read: read.clone(),
                            context: "BatchStreamOp",
                        }
                    })?;
                    lane_buf.push_name(name_map.string());
                }
                if self.include_quals {
                    let qual = seq_map.qual().ok_or_else(|| AntiseqError::NameError {
                        source: NameError::NotInRead(Name::StrType(StrType::Seq(lane_idx))),
                        read: read.clone(),
                        context: "BatchStreamOp",
                    })?;
                    lane_buf.push_qual(qual);
                }
            }
        }
        batch.len = reads.len();
        let emitted = reads.len();
        if !self.queue.push(batch) {
            return Err(AntiseqError::GraphExecution(
                "batch stream consumer cancelled".to_owned(),
            ));
        }
        if self.statistics_level.load(Ordering::Relaxed) != StatisticsLevel::Off as u8 {
            self.emitted_reads.fetch_add(emitted, Ordering::Relaxed);
        }
        Ok((Some(reads), false))
    }

    fn finish(&self) -> AntiseqResult<()> {
        self.queue.close();
        Ok(())
    }

    fn finish_existing(&self) -> AntiseqResult<()> {
        self.queue.close();
        Ok(())
    }
}

fn missing_lane_error(lane: usize, arity: usize) -> SeqprocError {
    SeqprocError::GraphExecution {
        source: AntiseqError::GraphExecution(format!(
            "requested output lane {lane} out of bounds for output arity {arity}"
        )),
    }
}

fn missing_str_type_error(str_type: StrType, read: &Read) -> SeqprocError {
    SeqprocError::GraphExecution {
        source: AntiseqError::NameError {
            source: NameError::NotInRead(Name::StrType(str_type)),
            read: read.clone(),
            context: "BatchConsumerOp",
        },
    }
}
