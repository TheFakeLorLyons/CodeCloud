pub mod checksum;

use checksum::checksum;

pub const CHANNELS: usize = 8;

/// One sample of every channel.
#[derive(Debug, PartialEq)]
pub struct Packet {
    pub samples: [i32; CHANNELS],
}

impl Packet {
    pub fn parse(bytes: &[u8]) -> Option<Packet> {
        let (body, sent) = bytes.split_at(bytes.len().checked_sub(1)?);
        if checksum(body) != sent[0] {
            return None;
        }
        let mut samples = [0; CHANNELS];
        for (sample, chunk) in samples.iter_mut().zip(body.chunks(3)) {
            *sample = Self::widen(chunk);
        }
        Some(Self { samples })
    }

    fn widen(chunk: &[u8]) -> i32 {
        chunk.iter().fold(0, |total, byte| total << 8 | i32::from(*byte))
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn refuses_a_wrong_checksum() {
        assert_eq!(None, Packet::parse(&[1, 2, 3, 4]));
    }
}
