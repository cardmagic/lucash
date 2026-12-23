//! Segmented lossless structural row storage. The common row omits a zero third
//! field and packs small metadata; arbitrary u32 values use an exact escape row.
use crate::packed_arena::PackedArena;

const CHUNK_ROWS: usize = 65_536;
const MAX_ROWS: usize = 100_000_000;
const MAX_BYTES: usize = if cfg!(target_pointer_width = "64") {
    2_147_483_648
} else {
    67_108_864
};
const ESCAPE: u32 = 1 << 31;
type Row = [u32; 7];

#[derive(Debug)]
struct Segment {
    primary: Vec<[u32; 4]>,
    escapes: Vec<Row>,
}

#[derive(Debug)]
pub(super) struct CompactRows {
    segments: Vec<Segment>,
    len: usize,
    maximum: usize,
    bytes: usize,
}

impl CompactRows {
    pub(super) fn new(maximum: usize) -> Result<Self, String> {
        if maximum == 0 || maximum > MAX_ROWS || maximum > MAX_BYTES / 16 {
            return Err("invalid compact arena row limit".into());
        }
        let mut segments = Vec::new();
        segments
            .try_reserve_exact(maximum.div_ceil(CHUNK_ROWS))
            .map_err(|_| "compact segment allocation failed")?;
        let bytes = segments
            .capacity()
            .checked_mul(size_of::<Segment>())
            .ok_or("compact memory overflow")?;
        if bytes > MAX_BYTES {
            return Err("compact memory limit exceeded".into());
        }
        Ok(Self {
            segments,
            len: 0,
            maximum,
            bytes,
        })
    }

    pub(super) const fn len(&self) -> usize {
        self.len
    }
    pub(super) const fn row_capacity_bytes(&self) -> usize {
        self.bytes
    }

    fn check_reserve(&self, bytes: usize) -> Result<(), String> {
        if self
            .bytes
            .checked_add(bytes)
            .ok_or("compact memory overflow")?
            > MAX_BYTES
        {
            return Err("compact memory limit exceeded".into());
        }
        Ok(())
    }

    fn ensure_segment(&mut self, segment_id: usize) -> Result<(), String> {
        if self.segments.len() == segment_id {
            let rows = CHUNK_ROWS.min(self.maximum - self.len);
            self.check_reserve(rows * 16)?;
            let mut primary = Vec::new();
            primary
                .try_reserve_exact(rows)
                .map_err(|_| "compact row allocation failed")?;
            let bytes = primary
                .capacity()
                .checked_mul(16)
                .ok_or("compact memory overflow")?;
            self.check_reserve(bytes)?;
            self.bytes += bytes;
            self.segments.push(Segment {
                primary,
                escapes: Vec::new(),
            });
        }
        Ok(())
    }

    fn append_escape(&mut self, segment_id: usize, row: Row) -> Result<[u32; 4], String> {
        let segment = self
            .segments
            .get(segment_id)
            .ok_or("compact segment missing")?;
        let old = segment.escapes.capacity();
        if segment.escapes.len() == old {
            let capacity = old.saturating_mul(2).clamp(1024, CHUNK_ROWS);
            self.check_reserve(capacity * 28)?;
            let mut replacement = Vec::new();
            replacement
                .try_reserve_exact(capacity)
                .map_err(|_| "compact escape allocation failed")?;
            self.check_reserve(replacement.capacity() * 28)?;
            replacement.extend_from_slice(&segment.escapes);
            self.bytes = self.bytes - old * 28 + replacement.capacity() * 28;
            self.segments
                .get_mut(segment_id)
                .ok_or("compact segment missing")?
                .escapes = replacement;
        }
        let storage = &mut self
            .segments
            .get_mut(segment_id)
            .ok_or("compact segment missing")?
            .escapes;
        let id = u32::try_from(storage.len()).map_err(|_| "compact escape ID overflow")?;
        storage.push(row);
        Ok([id, 0, ESCAPE, 0])
    }

    pub(super) fn append(&mut self, row: Row) -> Result<u32, String> {
        if self.len >= self.maximum {
            return Err("packed arena row limit exceeded".into());
        }
        let segment_id = self.len / CHUNK_ROWS;
        self.ensure_segment(segment_id)?;
        let [tag, first, second, third, layout, depth, flags] = row;
        let encoded = if tag < 256 && third == 0 && layout < 128 && depth < 65_536 {
            [first, second, tag | (layout << 8) | (depth << 15), flags]
        } else {
            self.append_escape(segment_id, row)?
        };
        let id = u32::try_from(self.len).map_err(|_| "compact term ID overflow")?;
        self.segments
            .get_mut(segment_id)
            .ok_or("compact segment missing")?
            .primary
            .push(encoded);
        self.len += 1;
        Ok(id)
    }

    pub(super) fn row(&self, id: u32) -> Result<Row, String> {
        let id = usize::try_from(id).map_err(|_| "invalid packed row ID")?;
        if id >= self.len {
            return Err("packed row ID out of range".into());
        }
        let segment = self
            .segments
            .get(id / CHUNK_ROWS)
            .ok_or("compact segment missing")?;
        let &[first, second, meta, flags] = segment
            .primary
            .get(id % CHUNK_ROWS)
            .ok_or("compact row missing")?;
        if meta == ESCAPE {
            return segment
                .escapes
                .get(usize::try_from(first).map_err(|_| "invalid compact escape ID")?)
                .copied()
                .ok_or_else(|| "compact escape ID out of range".into());
        }
        Ok([
            meta & 255,
            first,
            second,
            0,
            (meta >> 8) & 127,
            (meta >> 15) & 65_535,
            flags,
        ])
    }
}

#[derive(Debug)]
pub(super) enum TermRows {
    Fixed(PackedArena),
    Compact(CompactRows),
}

impl TermRows {
    pub(super) const fn len(&self) -> usize {
        match self {
            Self::Fixed(rows) => rows.len(),
            Self::Compact(rows) => rows.len(),
        }
    }
    pub(super) const fn row_capacity_bytes(&self) -> usize {
        match self {
            Self::Fixed(rows) => rows.row_capacity_bytes(),
            Self::Compact(rows) => rows.row_capacity_bytes(),
        }
    }
    pub(super) fn append(&mut self, row: Row) -> Result<u32, String> {
        match self {
            Self::Fixed(rows) => rows.append(0, &row),
            Self::Compact(rows) => rows.append(row),
        }
    }
    pub(super) fn row(&self, id: u32) -> Result<Row, String> {
        match self {
            Self::Fixed(rows) => rows
                .row(id)?
                .try_into()
                .map_err(|_| "invalid structural row width".into()),
            Self::Compact(rows) => rows.row(id),
        }
    }
}

#[cfg(test)]
mod tests;
