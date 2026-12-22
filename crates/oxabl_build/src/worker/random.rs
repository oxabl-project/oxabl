//! Random bytes for session tokens and build ids.

use std::sync::atomic::{AtomicU64, Ordering};
use std::time::{Duration, SystemTime, UNIX_EPOCH};

/// `N` random bytes from the operating system.
///
/// When the operating system gives none, the bytes are unique but can be guessed: the
/// callers need a name that no other thread or process has more than they need a secret.
pub fn bytes<const N: usize>() -> [u8; N] {
    let mut out = [0u8; N];
    if oxabl_sys::random::fill(&mut out).is_err() {
        let clock = SystemTime::now()
            .duration_since(UNIX_EPOCH)
            .unwrap_or_default();
        out = unique(clock);
    }
    out
}

/// Bytes that no other call in this process gives, also at the same `clock`: two threads
/// read the same time when the clock is coarse.
fn unique<const N: usize>(clock: Duration) -> [u8; N] {
    static CALLS: AtomicU64 = AtomicU64::new(0);
    let call = CALLS.fetch_add(1, Ordering::Relaxed);
    let seed = format!("{clock:?} {} {call}", std::process::id());
    let mut out = [0u8; N];
    blake3::Hasher::new()
        .update(seed.as_bytes())
        .finalize_xof()
        .fill(&mut out);
    out
}

/// 32 random hex digits.
pub fn token() -> String {
    bytes::<16>()
        .iter()
        .map(|byte| format!("{byte:02x}"))
        .collect()
}

/// A ULID: 48 bits of milliseconds and 80 random bits in Crockford base32.
pub fn build_id() -> String {
    const ALPHABET: &[u8; 32] = b"0123456789ABCDEFGHJKMNPQRSTVWXYZ";
    let millis = SystemTime::now()
        .duration_since(UNIX_EPOCH)
        .unwrap_or_default()
        .as_millis();
    let random = bytes::<10>();
    let mut random_bits: u128 = 0;
    for byte in random {
        random_bits = (random_bits << 8) | u128::from(byte);
    }
    let value = ((millis & ((1 << 48) - 1)) << 80) | random_bits;
    (0..26)
        .rev()
        .map(|i| ALPHABET[((value >> (i * 5)) & 31) as usize] as char)
        .collect()
}

#[cfg(test)]
mod tests {
    use std::collections::HashSet;

    use super::*;

    /// A build stores entries on several threads, each in a directory with a random name. A
    /// name that two threads share mixes two entries.
    #[test]
    fn threads_never_get_the_same_token() {
        const THREADS: usize = 8;
        const TOKENS: usize = 5_000;
        let all: Vec<String> = std::thread::scope(|scope| {
            let threads: Vec<_> = (0..THREADS)
                .map(|_| scope.spawn(|| (0..TOKENS).map(|_| token()).collect::<Vec<_>>()))
                .collect();
            threads
                .into_iter()
                .flat_map(|thread| thread.join().unwrap())
                .collect()
        });
        assert_eq!(all.len(), THREADS * TOKENS);
        assert_eq!(all.iter().collect::<HashSet<_>>().len(), all.len());
    }

    #[test]
    fn the_fallback_differs_when_the_clock_does_not() {
        let clock = Duration::from_nanos(1_700_000_000_123_456_700);
        let first: [u8; 16] = unique(clock);
        let second: [u8; 16] = unique(clock);
        assert_ne!(first, second);
    }
}
