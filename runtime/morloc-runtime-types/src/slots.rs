//! The slots of the two scalars whose value is not one fixed-width word.
//!
//! An Int is `[limbs: usize][word]`: with `limbs <= 1` the word is the value,
//! otherwise it is a relptr to `limbs` 8-byte limbs. A Variant is
//! `[tag: u8][zero bytes][relptr]`, the relptr naming the tagged arm's
//! fields, or RELNULL for an arm with none.

use crate::error::MorlocError;
use crate::schema::Schema;
use crate::shm_types::RelPtr;

pub const INT_SLOT_WIDTH: usize = 16;
pub const INT_WORD_OFFSET: usize = std::mem::size_of::<usize>();
pub const VARIANT_SLOT_WIDTH: usize = 16;
pub const VARIANT_PAYLOAD_OFFSET: usize = 8;

const _: () = assert!(INT_WORD_OFFSET + 8 == INT_SLOT_WIDTH);
const _: () = assert!(VARIANT_PAYLOAD_OFFSET + std::mem::size_of::<RelPtr>() == VARIANT_SLOT_WIDTH);

/// The limb count of the Int slot at `slot`.
///
/// # Safety
/// `slot` is an aligned, readable Int slot.
#[inline(always)]
pub unsafe fn int_limbs(slot: *const u8) -> usize {
    *(slot as *const usize)
}

/// The relptr in the Variant slot at `slot`.
///
/// # Safety
/// `slot` is an aligned, readable Variant slot.
#[inline(always)]
pub unsafe fn variant_payload(slot: *const u8) -> RelPtr {
    *(slot.add(VARIANT_PAYLOAD_OFFSET) as *const RelPtr)
}

/// The inline `[limbs, value]` pair of an Int holding `n`: one limb, even
/// for zero, so every value has one encoding.
#[inline]
pub const fn inline_i64(n: i64) -> [i64; 2] {
    [1, n]
}

/// The inline pair of an Int whose two's-complement limbs are `limbs`, or
/// `None` when it needs more than one limb.
#[inline]
pub fn inline_bigint(limbs: &[u64]) -> Option<[i64; 2]> {
    match limbs {
        [] => Some(inline_i64(0)),
        [v] => Some(inline_i64(v.cast_signed())),
        _ => None,
    }
}

/// The text of the error for a Variant tag past its type's arms.
pub fn variant_tag_message(tag: impl std::fmt::Display, n_arms: usize) -> String {
    format!("variant tag {tag} is out of range; the type has {n_arms} arms")
}

pub fn variant_tag_error(tag: impl std::fmt::Display, n_arms: usize) -> MorlocError {
    MorlocError::Serialization(variant_tag_message(tag, n_arms))
}

/// The schema of the arm a Variant of `schema` with `tag` holds.
#[inline]
pub fn variant_arm(schema: &Schema, tag: u8) -> Result<&Schema, MorlocError> {
    schema.parameters.get(tag as usize).ok_or_else(|| variant_tag_error(tag, schema.size))
}
