//! Typed, bounded input topology used by [`crate::execute::RunConfig`].

use std::{
    fmt, io,
    path::{Path, PathBuf},
    sync::{Arc, Mutex, PoisonError},
};

/// Publicly supported logical FASTQ arity. The representation is reserved for
/// a future small increase without promising unbounded dynamic lanes.
/// Deliberately bounded public lane arity. Eight covers current official
/// seqspec assay examples while retaining compact fixed-capacity hot-path
/// storage in ANTISEQUENCE; it is a safety bound, not a dynamic-language ABI.
pub const MAX_INPUT_LANES: usize = 8;

/// A caller-supplied FASTQ byte stream used as an input source.
///
/// The stream may be plain or gzip-compressed FASTQ; compression is detected
/// from the leading bytes, as it is for stdin. The handle is cheap to clone so
/// that [`crate::execute::RunConfig`] stays `Clone`, but the underlying reader
/// is single-use: the first run that reaches graph construction takes it, and
/// any later run with a clone of the same handle fails with
/// [`crate::error::InputTopologyError::ReaderAlreadyConsumed`].
#[derive(Clone)]
pub struct ReaderSource {
    inner: Arc<Mutex<Option<Box<dyn io::Read + Send>>>>,
}

impl ReaderSource {
    pub fn new(reader: impl io::Read + Send + 'static) -> Self {
        Self {
            inner: Arc::new(Mutex::new(Some(Box::new(reader)))),
        }
    }

    pub(crate) fn take(&self) -> Option<Box<dyn io::Read + Send>> {
        self.inner
            .lock()
            .unwrap_or_else(PoisonError::into_inner)
            .take()
    }
}

impl fmt::Debug for ReaderSource {
    fn fmt(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        formatter.write_str("ReaderSource(..)")
    }
}

/// Handles compare equal only when they refer to the same underlying stream.
impl PartialEq for ReaderSource {
    fn eq(&self, other: &Self) -> bool {
        Arc::ptr_eq(&self.inner, &other.inner)
    }
}

impl Eq for ReaderSource {}

/// A caller-supplied byte sink that receives one lane of FASTQ output.
///
/// Records are written uncompressed; wrap the sink in an encoder to compress.
/// The sink is flushed when the run finishes and dropped before
/// [`crate::execute::run`] returns, so a pipe-backed sink signals end-of-file
/// to its consumer. Like [`ReaderSource`], the handle is cloneable but the
/// underlying writer is single-use.
#[derive(Clone)]
pub struct WriterTarget {
    inner: Arc<Mutex<Option<Box<dyn io::Write + Send>>>>,
}

impl WriterTarget {
    pub fn new(writer: impl io::Write + Send + 'static) -> Self {
        Self {
            inner: Arc::new(Mutex::new(Some(Box::new(writer)))),
        }
    }

    pub(crate) fn take(&self) -> Option<Box<dyn io::Write + Send>> {
        self.inner
            .lock()
            .unwrap_or_else(PoisonError::into_inner)
            .take()
    }
}

impl fmt::Debug for WriterTarget {
    fn fmt(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        formatter.write_str("WriterTarget(..)")
    }
}

/// Handles compare equal only when they refer to the same underlying sink.
impl PartialEq for WriterTarget {
    fn eq(&self, other: &Self) -> bool {
        Arc::ptr_eq(&self.inner, &other.inner)
    }
}

impl Eq for WriterTarget {}

/// One FASTQ source.
#[derive(Debug, Clone, PartialEq, Eq)]
#[non_exhaustive]
pub enum InputSource {
    Path(PathBuf),
    Stdin,
    /// A caller-supplied in-process stream; see [`ReaderSource`].
    Reader(ReaderSource),
}

impl InputSource {
    pub fn path(&self) -> Option<&Path> {
        match self {
            Self::Path(path) => Some(path),
            Self::Stdin | Self::Reader(_) => None,
        }
    }

    /// Read FASTQ from a caller-supplied stream instead of a path or stdin.
    pub fn reader(reader: impl io::Read + Send + 'static) -> Self {
        Self::Reader(ReaderSource::new(reader))
    }

    /// Whether this source is a stream (stdin or a caller-supplied reader)
    /// rather than a path.
    pub fn is_stream(&self) -> bool {
        !matches!(self, Self::Path(_))
    }

    /// Interpret the conventional CLI spelling `-` as stdin.
    pub fn from_cli_path(path: impl Into<PathBuf>) -> Self {
        let path = path.into();
        if path == Path::new("-") {
            Self::Stdin
        } else {
            Self::Path(path)
        }
    }

    pub fn kind(&self) -> &'static str {
        match self {
            Self::Path(_) => "path",
            Self::Stdin => "stdin",
            Self::Reader(_) => "reader",
        }
    }
}

impl<P: Into<PathBuf>> From<P> for InputSource {
    fn from(path: P) -> Self {
        Self::Path(path.into())
    }
}

/// One FASTQ output destination.
#[derive(Debug, Clone, PartialEq, Eq)]
#[non_exhaustive]
pub enum OutputTarget {
    Path(PathBuf),
    Stdout,
    Discard,
    /// A caller-supplied in-process sink; see [`WriterTarget`].
    Writer(WriterTarget),
}

impl OutputTarget {
    /// Write FASTQ to a caller-supplied sink instead of a path or stdout.
    pub fn writer(writer: impl io::Write + Send + 'static) -> Self {
        Self::Writer(WriterTarget::new(writer))
    }

    /// Interpret the conventional CLI spelling `-` as stdout.
    pub fn from_cli_path(path: impl Into<PathBuf>) -> Self {
        let path = path.into();
        if path == Path::new("-") {
            Self::Stdout
        } else {
            Self::Path(path)
        }
    }

    pub fn kind(&self) -> &'static str {
        match self {
            Self::Path(_) => "path",
            Self::Stdout => "stdout",
            Self::Discard => "discard",
            Self::Writer(_) => "writer",
        }
    }
}

/// One biological read lane, split across ordered file shards.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct InputLane {
    pub shards: Vec<InputSource>,
}

impl InputLane {
    pub fn new(shards: impl IntoIterator<Item = impl Into<InputSource>>) -> Self {
        Self {
            shards: shards.into_iter().map(Into::into).collect(),
        }
    }

    pub fn single(source: impl Into<InputSource>) -> Self {
        Self {
            shards: vec![source.into()],
        }
    }
}
