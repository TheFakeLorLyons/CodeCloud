//! Xorshift32, which draws the same numbers in every language here.

/// A generator, which never ends as an iterator.
#[derive(Clone, Debug)]
pub struct Xorshift32(u32);

const GOLDEN: u32 = 0x9E37_79B9;

impl Xorshift32 {
    /// One whose numbers follow from `seed` alone.
    pub const fn new(seed: u32) -> Self {
        let state = seed ^ GOLDEN;
        Self(if state == 0 { 1 } else { state })
    }

    /// A number from 0 up to `count`, which is left out.
    pub fn below(&mut self, count: usize) -> usize {
        self.draw() as usize % count
    }

    /// One of `items`, or `None` when there are none, drawing no number.
    pub fn choice<T: Copy>(&mut self, items: &[T]) -> Option<T> {
        if items.is_empty() { None } else { Some(items[self.below(items.len())]) }
    }

    fn draw(&mut self) -> u32 {
        self.0 ^= self.0 << 13;
        self.0 ^= self.0 >> 17;
        self.0 ^= self.0 << 5;
        self.0
    }
}

impl Iterator for Xorshift32 {
    type Item = u32;

    fn next(&mut self) -> Option<Self::Item> {
        Some(self.draw())
    }
}

impl From<u32> for Xorshift32 {
    fn from(seed: u32) -> Self {
        Self::new(seed)
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn a_seed_that_cancels_out_still_draws() {
        assert_eq!(Xorshift32::new(GOLDEN).0, 1);
        assert_eq!(Xorshift32::from(7).take(2).collect::<Vec<_>>().len(), 2);
    }
}
