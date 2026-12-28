//! # Packets from the board
//!
//! Reads what the board sends.

mod packet;

pub use packet::checksum::checksum;
pub use packet::{Packet, CHANNELS};
