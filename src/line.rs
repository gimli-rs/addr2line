use alloc::boxed::Box;
use alloc::string::{String, ToString};
use alloc::vec::Vec;
use core::cmp::Ordering;
use core::convert::TryFrom;
use core::num::NonZeroU64;

use crate::{Error, LazyResult, Location};

pub(crate) struct LazyLines(LazyResult<Lines>);

impl LazyLines {
    pub(crate) fn new() -> Self {
        LazyLines(LazyResult::new())
    }

    pub(crate) fn borrow<R: gimli::Reader>(
        &self,
        dw_unit: gimli::UnitRef<R>,
        ilnp: &gimli::IncompleteLineProgram<R, R::Offset>,
    ) -> Result<&Lines, Error> {
        self.0
            .get_or_init(|| Lines::parse(dw_unit, ilnp.clone()))
            .as_ref()
            .map_err(Error::clone)
    }
}

struct LineSequence {
    start: u64,
    end: u64,
    rows: LineRows,
}

impl LineSequence {
    fn row_address(&self, row: &LineRow) -> u64 {
        self.start + u64::from(row.offset)
    }
}

enum LineRows {
    Small(Box<[SmallLineRow]>),
    Large(Box<[LineRow]>),
}

impl LineRows {
    fn new(large: bool, rows: &[LineRow]) -> Self {
        if large {
            LineRows::Large(rows.into())
        } else {
            LineRows::Small(rows.iter().map(SmallLineRow::new).collect())
        }
    }
}

#[derive(Clone, Copy)]
struct LineRow {
    offset: u32,
    file_index: u32,
    line: u32,
    column: u32,
}

struct SmallLineRow {
    offset: u16,
    file_index: u16,
    line: u16,
    column: u16,
}

impl SmallLineRow {
    /// Caller must have checked if values fit.
    fn new(row: &LineRow) -> Self {
        SmallLineRow {
            offset: row.offset as u16,
            file_index: row.file_index as u16,
            line: row.line as u16,
            column: row.column as u16,
        }
    }

    fn get(&self) -> LineRow {
        LineRow {
            offset: self.offset.into(),
            file_index: self.file_index.into(),
            line: self.line.into(),
            column: self.column.into(),
        }
    }
}

pub(crate) struct Lines {
    files: Box<[String]>,
    sequences: Box<[LineSequence]>,
}

impl Lines {
    fn parse<R: gimli::Reader>(
        dw_unit: gimli::UnitRef<R>,
        ilnp: gimli::IncompleteLineProgram<R, R::Offset>,
    ) -> Result<Self, Error> {
        let mut sequences = Vec::new();
        let mut sequence_start = 0;
        let mut sequence_large = false;
        let mut sequence_rows = Vec::<LineRow>::new();
        let mut rows = ilnp.rows();
        while let Some((_, row)) = rows.next_row()? {
            let address = row.address();
            if row.end_sequence() {
                if !sequence_rows.is_empty() {
                    if sequence_start < address {
                        sequences.push(LineSequence {
                            start: sequence_start,
                            end: address,
                            rows: LineRows::new(sequence_large, &sequence_rows),
                        });
                    }
                    sequence_rows.clear();
                    sequence_large = false;
                }
                continue;
            }

            if sequence_rows.is_empty() {
                sequence_start = address;
            }
            let Some(offset) = address.checked_sub(sequence_start) else {
                // Addresses within a sequence must not decrease.
                continue;
            };
            let offset = match u32::try_from(offset) {
                Ok(offset) => offset,
                Err(_) => {
                    // Split sequence to fit offset in u32.
                    sequences.push(LineSequence {
                        start: sequence_start,
                        end: address,
                        rows: LineRows::new(sequence_large, &sequence_rows),
                    });
                    sequence_rows.clear();
                    sequence_large = false;
                    sequence_start = address;
                    0
                }
            };

            // Convert file index to save memory. u32::MAX maps to None later.
            let file_index = u32::try_from(row.file_index()).unwrap_or(u32::MAX);
            // Convert line and column to u32 to save a little memory.
            // We'll handle the special case of line 0 later,
            // and return left edge as column 0 in the public API.
            let line = row.line().map(NonZeroU64::get).unwrap_or(0) as u32;
            let column = match row.column() {
                gimli::ColumnType::LeftEdge => 0,
                gimli::ColumnType::Column(x) => x.get() as u32,
            };
            sequence_large |= (offset > u32::from(u16::MAX))
                | (file_index > u32::from(u16::MAX))
                | (line > u32::from(u16::MAX))
                | (column > u32::from(u16::MAX));

            if let Some(last_row) = sequence_rows.last_mut() {
                if last_row.offset == offset {
                    last_row.file_index = file_index;
                    last_row.line = line;
                    last_row.column = column;
                    continue;
                }
            }

            sequence_rows.push(LineRow {
                offset,
                file_index,
                line,
                column,
            });
        }
        sequences.sort_unstable_by_key(|x| x.start);

        let mut files = Vec::new();
        let header = rows.header();
        match header.file(0) {
            Some(file) => files.push(render_file(dw_unit, file, header)?),
            None => files.push(String::from("")), // DWARF version <= 4 may not have 0th index
        }
        let mut index = 1;
        while let Some(file) = header.file(index) {
            files.push(render_file(dw_unit, file, header)?);
            index += 1;
        }

        Ok(Self {
            files: files.into_boxed_slice(),
            sequences: sequences.into_boxed_slice(),
        })
    }

    pub(crate) fn file(&self, index: u64) -> Option<&str> {
        self.files.get(index as usize).map(String::as_str)
    }

    pub(crate) fn ranges(&self) -> impl Iterator<Item = gimli::Range> + '_ {
        self.sequences.iter().map(|sequence| gimli::Range {
            begin: sequence.start,
            end: sequence.end,
        })
    }

    fn row_location(&self, row: &LineRow) -> Location<'_> {
        let file = self.files.get(row.file_index as usize).map(String::as_str);
        Location {
            file,
            line: if row.line != 0 { Some(row.line) } else { None },
            // If row.line is specified then row.column always has meaning.
            column: if row.line != 0 {
                Some(row.column)
            } else {
                None
            },
        }
    }

    pub(crate) fn find_location(&self, probe: u64) -> Result<Option<Location<'_>>, Error> {
        let seq_idx = match self.find_sequence(probe) {
            Ok(x) => x,
            Err(_) => return Ok(None),
        };
        let sequence = &self.sequences[seq_idx];

        let idx = match self.find_row(sequence, probe) {
            Ok(x) => x,
            Err(0) => return Ok(None),
            Err(x) => x - 1,
        };
        Ok(self.row(sequence, idx).map(|row| self.row_location(&row)))
    }

    pub(crate) fn find_location_range(
        &self,
        probe_low: u64,
        probe_high: u64,
    ) -> Result<LineLocationRangeIter<'_>, Error> {
        let seq_idx = match self.find_sequence(probe_low) {
            Ok(x) => x,
            Err(x) => x, // probe below sequence, but range could overlap
        };

        let row_idx = if let Some(seq) = self.sequences.get(seq_idx) {
            match self.find_row(seq, probe_low) {
                Ok(x) => x,
                Err(0) => 0, // probe below sequence, but range could overlap
                Err(x) => x - 1,
            }
        } else {
            0
        };

        Ok(LineLocationRangeIter {
            lines: self,
            seq_idx,
            row_idx,
            probe_high,
        })
    }

    fn find_sequence(&self, probe: u64) -> Result<usize, usize> {
        self.sequences.binary_search_by(|sequence| {
            if probe < sequence.start {
                Ordering::Greater
            } else if probe >= sequence.end {
                Ordering::Less
            } else {
                Ordering::Equal
            }
        })
    }

    fn find_row(&self, sequence: &LineSequence, probe: u64) -> Result<usize, usize> {
        let offset = probe.saturating_sub(sequence.start);
        match &sequence.rows {
            LineRows::Small(rows) => {
                rows.binary_search_by(|row| u64::from(row.offset).cmp(&offset))
            }
            LineRows::Large(rows) => {
                rows.binary_search_by(|row| u64::from(row.offset).cmp(&offset))
            }
        }
    }

    fn row(&self, sequence: &LineSequence, index: usize) -> Option<LineRow> {
        match &sequence.rows {
            LineRows::Small(rows) => rows.get(index).map(SmallLineRow::get),
            LineRows::Large(rows) => rows.get(index).copied(),
        }
    }
}

pub(crate) struct LineLocationRangeIter<'ctx> {
    lines: &'ctx Lines,
    seq_idx: usize,
    row_idx: usize,
    probe_high: u64,
}

impl<'ctx> Iterator for LineLocationRangeIter<'ctx> {
    type Item = (u64, u64, Location<'ctx>);

    fn next(&mut self) -> Option<(u64, u64, Location<'ctx>)> {
        while let Some(seq) = self.lines.sequences.get(self.seq_idx) {
            if seq.start >= self.probe_high {
                break;
            }

            match self.lines.row(seq, self.row_idx) {
                Some(row) => {
                    let address = seq.row_address(&row);
                    if address >= self.probe_high {
                        break;
                    }

                    let nextaddr = self
                        .lines
                        .row(seq, self.row_idx + 1)
                        .map(|row| seq.row_address(&row))
                        .unwrap_or(seq.end);

                    let item = (address, nextaddr - address, self.lines.row_location(&row));
                    self.row_idx += 1;

                    return Some(item);
                }
                None => {
                    self.seq_idx += 1;
                    self.row_idx = 0;
                }
            }
        }
        None
    }
}

fn render_file<R: gimli::Reader>(
    dw_unit: gimli::UnitRef<R>,
    file: &gimli::FileEntry<R, R::Offset>,
    header: &gimli::LineProgramHeader<R, R::Offset>,
) -> Result<String, gimli::Error> {
    let mut path = if let Some(ref comp_dir) = dw_unit.comp_dir {
        comp_dir.to_string_lossy()?.into_owned()
    } else {
        String::new()
    };

    // The directory index 0 is defined to correspond to the compilation unit directory.
    if file.directory_index() != 0 {
        if let Some(directory) = file.directory(header) {
            path_push(
                &mut path,
                dw_unit.attr_string(directory)?.to_string_lossy()?.as_ref(),
            );
        }
    }

    path_push(
        &mut path,
        dw_unit
            .attr_string(file.path_name())?
            .to_string_lossy()?
            .as_ref(),
    );

    Ok(path)
}

fn path_push(path: &mut String, p: &str) {
    if has_forward_slash_root(p) || has_backward_slash_root(p) {
        *path = p.to_string();
    } else {
        let dir_separator = if has_backward_slash_root(path.as_str()) {
            '\\'
        } else {
            '/'
        };

        if !path.is_empty() && !path.ends_with(dir_separator) {
            path.push(dir_separator);
        }
        *path += p;
    }
}

/// Check if the path in the given string has a unix style root
fn has_forward_slash_root(p: &str) -> bool {
    p.starts_with('/') || p.get(1..3) == Some(":/")
}

/// Check if the path in the given string has a windows style root
fn has_backward_slash_root(p: &str) -> bool {
    p.starts_with('\\') || p.get(1..3) == Some(":\\")
}
