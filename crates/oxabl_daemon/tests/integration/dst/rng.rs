//! Deterministic pseudo-random number generator for simulation testing.
//!
//! Uses SplitMix64 seeding and Xoshiro256++ generation in pure `std` so a given
//! `u64` seed produces the exact same sequence across platforms and Rust
//! versions without adding an external crate dependency.

/// Deterministic PRNG with a stable cross-platform output stream.
#[derive(Debug, Clone)]
pub struct SimRng {
    state: [u64; 4],
}

impl SimRng {
    /// Create a generator seeded from `seed`.
    pub fn new(seed: u64) -> Self {
        let mut sm = seed;
        let mut next_sm = || {
            sm = sm.wrapping_add(0x9E37_79B9_7F4A_7C15);
            let mut z = sm;
            z = (z ^ (z >> 30)).wrapping_mul(0xBF58_476D_1CE4_E5B9);
            z = (z ^ (z >> 27)).wrapping_mul(0x94D0_49BB_1331_11EB);
            z ^ (z >> 31)
        };
        let state = [next_sm(), next_sm(), next_sm(), next_sm()];
        assert!(state.iter().any(|&v| v != 0), "xoshiro state is non-zero");
        SimRng { state }
    }

    /// Generate the next uniform `u64`.
    pub fn next_u64(&mut self) -> u64 {
        let result = self.state[0]
            .wrapping_add(self.state[3])
            .rotate_left(23)
            .wrapping_add(self.state[0]);
        let t = self.state[1] << 17;
        self.state[2] ^= self.state[0];
        self.state[3] ^= self.state[1];
        self.state[1] ^= self.state[2];
        self.state[0] ^= self.state[3];
        self.state[2] ^= t;
        self.state[3] = self.state[3].rotate_left(45);
        result
    }

    /// Uniform integer in `0..upper`.
    pub fn gen_range(&mut self, upper: usize) -> usize {
        assert!(upper > 0, "upper bound must be positive");
        let upper_u64 = u64::try_from(upper).expect("usize fits in u64");
        let zone = u64::MAX - (u64::MAX % upper_u64);
        loop {
            let value = self.next_u64();
            if value < zone {
                return usize::try_from(value % upper_u64).expect("remainder fits in usize");
            }
        }
    }

    /// True with probability `numerator / denominator`.
    pub fn gen_bool(&mut self, numerator: u32, denominator: u32) -> bool {
        assert!(denominator > 0, "denominator must be positive");
        assert!(
            numerator <= denominator,
            "numerator must not exceed denominator"
        );
        self.gen_range(denominator as usize) < (numerator as usize)
    }

    /// Pick one element uniformly from a non-empty slice.
    pub fn choose<'a, T>(&mut self, slice: &'a [T]) -> &'a T {
        assert!(!slice.is_empty(), "cannot choose from empty slice");
        &slice[self.gen_range(slice.len())]
    }
}
