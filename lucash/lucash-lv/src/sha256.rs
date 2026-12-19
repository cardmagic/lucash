//! SHA-256, as FIPS 180-4 defines it.

use std::fmt::Write as _;

const INITIAL: [u32; 8] = [
    0x6a09_e667,
    0xbb67_ae85,
    0x3c6e_f372,
    0xa54f_f53a,
    0x510e_527f,
    0x9b05_688c,
    0x1f83_d9ab,
    0x5be0_cd19,
];

const ROUNDS: [u32; 64] = [
    0x428a_2f98,
    0x7137_4491,
    0xb5c0_fbcf,
    0xe9b5_dba5,
    0x3956_c25b,
    0x59f1_11f1,
    0x923f_82a4,
    0xab1c_5ed5,
    0xd807_aa98,
    0x1283_5b01,
    0x2431_85be,
    0x550c_7dc3,
    0x72be_5d74,
    0x80de_b1fe,
    0x9bdc_06a7,
    0xc19b_f174,
    0xe49b_69c1,
    0xefbe_4786,
    0x0fc1_9dc6,
    0x240c_a1cc,
    0x2de9_2c6f,
    0x4a74_84aa,
    0x5cb0_a9dc,
    0x76f9_88da,
    0x983e_5152,
    0xa831_c66d,
    0xb003_27c8,
    0xbf59_7fc7,
    0xc6e0_0bf3,
    0xd5a7_9147,
    0x06ca_6351,
    0x1429_2967,
    0x27b7_0a85,
    0x2e1b_2138,
    0x4d2c_6dfc,
    0x5338_0d13,
    0x650a_7354,
    0x766a_0abb,
    0x81c2_c92e,
    0x9272_2c85,
    0xa2bf_e8a1,
    0xa81a_664b,
    0xc24b_8b70,
    0xc76c_51a3,
    0xd192_e819,
    0xd699_0624,
    0xf40e_3585,
    0x106a_a070,
    0x19a4_c116,
    0x1e37_6c08,
    0x2748_774c,
    0x34b0_bcb5,
    0x391c_0cb3,
    0x4ed8_aa4a,
    0x5b9c_ca4f,
    0x682e_6ff3,
    0x748f_82ee,
    0x78a5_636f,
    0x84c8_7814,
    0x8cc7_0208,
    0x90be_fffa,
    0xa450_6ceb,
    0xbef9_a3f7,
    0xc671_78f2,
];

const BLOCK: usize = 64;

/// A SHA-256 hash that takes its bytes in parts.
#[derive(Debug)]
pub struct Sha256 {
    state: [u32; 8],
    pending: Vec<u8>,
    length: u64,
}

impl Default for Sha256 {
    fn default() -> Self {
        Self {
            state: INITIAL,
            pending: Vec::new(),
            length: 0,
        }
    }
}

impl Sha256 {
    /// Returns a hash without bytes.
    pub fn new() -> Self {
        Self::default()
    }

    /// Adds bytes to the hash.
    pub fn update(&mut self, bytes: &[u8]) {
        let count = u64::try_from(bytes.len()).unwrap_or(u64::MAX);
        self.length = self.length.wrapping_add(count);
        self.pending.extend_from_slice(bytes);
        let (blocks, rest) = self.pending.as_chunks::<BLOCK>();
        for block in blocks {
            compress(&mut self.state, block);
        }
        self.pending = rest.to_vec();
    }

    /// Returns the hash as 64 lowercase hexadecimal digits.
    pub fn finish_hex(self) -> String {
        self.finish()
            .iter()
            .fold(String::with_capacity(64), |mut text, byte| {
                let _ = write!(text, "{byte:02x}");
                text
            })
    }

    /// Returns the hash as 32 bytes.
    pub fn finish(mut self) -> [u8; 32] {
        let bits = self.length.wrapping_mul(8);
        let mut padding = vec![0x80_u8];
        let used = (self.pending.len() + 1) % BLOCK;
        let zeros = (BLOCK + BLOCK - 8 - used) % BLOCK;
        padding.resize(1 + zeros, 0);
        padding.extend_from_slice(&bits.to_be_bytes());
        self.pending.extend_from_slice(&padding);
        let pending = std::mem::take(&mut self.pending);
        for block in pending.as_chunks::<BLOCK>().0 {
            compress(&mut self.state, block);
        }
        let mut bytes = [0; 32];
        for (chunk, word) in bytes.as_chunks_mut::<4>().0.iter_mut().zip(self.state) {
            *chunk = word.to_be_bytes();
        }
        bytes
    }
}

/// Returns the SHA-256 hash of bytes as 64 lowercase hexadecimal digits.
pub fn hex(bytes: &[u8]) -> String {
    let mut hasher = Sha256::new();
    hasher.update(bytes);
    hasher.finish_hex()
}

/// Adds one block of 64 bytes to the state.
fn compress(state: &mut [u32; 8], block: &[u8; BLOCK]) {
    let mut window = [0_u32; 16];
    for (word, bytes) in window.iter_mut().zip(block.as_chunks::<4>().0) {
        *word = u32::from_be_bytes(*bytes);
    }
    let mut working = *state;
    for constant in ROUNDS {
        let word = window[0];
        let next = small_sigma1(window[14])
            .wrapping_add(window[9])
            .wrapping_add(small_sigma0(window[1]))
            .wrapping_add(window[0]);
        window.rotate_left(1);
        window[15] = next;
        working = round(working, constant.wrapping_add(word));
    }
    for (value, added) in state.iter_mut().zip(working) {
        *value = value.wrapping_add(added);
    }
}

/// Returns the working values after one round. `input` is the round
/// constant plus the word of the message schedule.
const fn round(working: [u32; 8], input: u32) -> [u32; 8] {
    let [first, second, third, fourth, fifth, sixth, seventh, eighth] = working;
    let choice = (fifth & sixth) ^ (!fifth & seventh);
    let temporary1 = eighth
        .wrapping_add(big_sigma1(fifth))
        .wrapping_add(choice)
        .wrapping_add(input);
    let majority = (first & second) ^ (first & third) ^ (second & third);
    let temporary2 = big_sigma0(first).wrapping_add(majority);
    [
        temporary1.wrapping_add(temporary2),
        first,
        second,
        third,
        fourth.wrapping_add(temporary1),
        fifth,
        sixth,
        seventh,
    ]
}

const fn big_sigma0(word: u32) -> u32 {
    word.rotate_right(2) ^ word.rotate_right(13) ^ word.rotate_right(22)
}

const fn big_sigma1(word: u32) -> u32 {
    word.rotate_right(6) ^ word.rotate_right(11) ^ word.rotate_right(25)
}

const fn small_sigma0(word: u32) -> u32 {
    word.rotate_right(7) ^ word.rotate_right(18) ^ (word >> 3)
}

const fn small_sigma1(word: u32) -> u32 {
    word.rotate_right(17) ^ word.rotate_right(19) ^ (word >> 10)
}
