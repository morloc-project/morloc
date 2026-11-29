//! A stream's write buffer: an `Array` header, an index of `cap` records of
//! `w` bytes each, then the records' variable-length bytes (SLOT-20).

use morloc_runtime_types::shm_types::Array;

/// Bytes of the buffer's `Array` header; record 0 starts here.
pub(crate) const HDR: usize = std::mem::size_of::<Array>();

#[derive(Clone, Copy)]
pub(crate) struct BufLayout {
    pub(crate) w: usize,
    pub(crate) cap: usize,
}

impl BufLayout {
    #[inline(always)]
    pub(crate) const fn new(w: usize, cap: usize) -> Self {
        BufLayout { w, cap }
    }

    /// Offset of record `i`.
    #[inline(always)]
    pub(crate) const fn slot(self, i: usize) -> usize {
        record_at(self.w, i)
    }

    /// Offset of the variable-length region, just past the index.
    #[inline(always)]
    pub(crate) const fn data_start(self) -> usize {
        self.slot(self.cap)
    }

    /// Offset `used` bytes into the variable-length region; with `used`
    /// the region's length, the buffer's whole length.
    #[inline(always)]
    pub(crate) const fn data_at(self, used: usize) -> usize {
        self.data_start() + used
    }
}

/// Offset of record `i` of `w` bytes, whatever the index's capacity.
#[inline(always)]
pub(crate) const fn record_at(w: usize, i: usize) -> usize {
    HDR + i * w
}

/// The most records of `w` bytes a buffer of `buf_size` bytes can index.
#[inline(always)]
pub(crate) const fn max_records(buf_size: usize, w: usize) -> usize {
    buf_size.saturating_sub(HDR) / if w == 0 { 1 } else { w }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn the_layout_is_header_then_index_then_data() {
        assert_eq!(HDR, 16);
        let l = BufLayout::new(24, 10);
        assert_eq!((l.slot(0), l.slot(3), l.data_start(), l.data_at(5)), (16, 88, 256, 261));
        assert_eq!(max_records(16 + 24 * 7 + 5, 24), 7);
        assert_eq!(max_records(8, 0), 0);
        assert_eq!(max_records(20, 0), 4);
    }
}
