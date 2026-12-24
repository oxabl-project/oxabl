//! The byte scan of a word. It reads the first bytes one at a time. On a target
//! with vector instructions in its baseline it then classifies 16 bytes at once,
//! in plain Rust that the compiler turns into vector compares: no intrinsic,
//! run-time detection or `unsafe`. Other targets, wasm32 among them, read every
//! byte one at a time, and that form is the oracle of the block form.

/// Whether the target compares 16 bytes in a few instructions. Without that,
/// the block form costs more than the byte loop.
const BLOCKS: bool = cfg!(any(target_feature = "sse2", target_feature = "neon"));

/// The bytes read one at a time before the first block. Most words end here, and
/// the branch predictor then runs ahead of the loop, while the run length of a
/// block holds up the start of the next token (`docs/performance.md`).
const HEAD_LEN: usize = 8;

/// The bytes that continue a word with no further test: the word bytes of the
/// lexer without `&`, which can start the directive `&THEN` in a condition.
const PLAIN_WORD_BYTES: [bool; 256] = {
    let mut table = [false; 256];
    let mut b: u8 = 0;
    loop {
        table[b as usize] =
            b.is_ascii_alphanumeric() || matches!(b, b'_' | b'-' | b'#' | b'$' | b'%');
        if b == u8::MAX {
            break;
        }
        b += 1;
    }
    table
};

/// The first position at or after `from` whose byte is not a plain word byte,
/// or the length of `bytes`. `from` is at most that length.
#[inline]
pub(crate) fn plain_word_end(bytes: &[u8], from: usize) -> usize {
    debug_assert!(from <= bytes.len());
    let mut pos = from;
    if BLOCKS {
        for _ in 0..HEAD_LEN {
            match bytes.get(pos) {
                Some(&byte) if PLAIN_WORD_BYTES[usize::from(byte)] => pos += 1,
                _ => return pos,
            }
        }
        while let Some(block) = bytes.get(pos..).and_then(<[u8]>::first_chunk::<16>) {
            let run = plain_word_run(block);
            pos += run;
            if run < 16 {
                return pos;
            }
        }
    }
    plain_word_end_scalar(bytes, pos)
}

/// The count of plain word bytes at the start of `block`, 0 to 16. The loop has
/// no branch and no table, so the compiler makes vector compares of it.
#[inline]
fn plain_word_run(block: &[u8; 16]) -> usize {
    let mut flags = [0u8; 16];
    for (flag, &byte) in flags.iter_mut().zip(block) {
        let letter = (byte | 0x20).wrapping_sub(b'a') <= b'z' - b'a';
        let digit = byte.wrapping_sub(b'0') <= b'9' - b'0';
        let sign = byte.wrapping_sub(b'#') <= b'%' - b'#';
        let word = letter | digit | sign | (byte == b'_') | (byte == b'-');
        *flag = u8::from(word).wrapping_neg();
    }
    (u128::from_le_bytes(flags).trailing_ones() / 8) as usize
}

/// [`plain_word_end`] one byte at a time.
#[inline]
fn plain_word_end_scalar(bytes: &[u8], from: usize) -> usize {
    let mut pos = from;
    while pos < bytes.len() && PLAIN_WORD_BYTES[usize::from(bytes[pos])] {
        pos += 1;
    }
    pos
}

#[cfg(test)]
mod tests {
    use super::*;

    /// Every byte value, at every place of a block, after a run of word bytes.
    #[test]
    fn a_run_ends_at_the_first_byte_the_scalar_form_ends_at() {
        for byte in 0..=u8::MAX {
            for place in 0..40 {
                let mut bytes = [b'a'; 40];
                bytes[place] = byte;
                for from in 0..=bytes.len() {
                    assert_eq!(
                        plain_word_end(&bytes, from),
                        plain_word_end_scalar(&bytes, from),
                        "byte {byte:#04x} at {place} from {from}"
                    );
                }
            }
        }
    }

    #[test]
    fn a_run_of_each_length_ends_at_its_length_and_at_the_end_of_the_text() {
        for len in 0..=130 {
            for byte in *b"azAZ09_-#$%" {
                let run = vec![byte; len];
                assert_eq!(plain_word_end(&run, 0), len, "{byte} {len}");
                let closed = [run.as_slice(), b".", &[byte; 20]].concat();
                assert_eq!(plain_word_end(&closed, 0), len, "{byte} {len} then .");
            }
        }
    }
}
