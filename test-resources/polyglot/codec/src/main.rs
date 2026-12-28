use eeg_codec::{checksum, Packet};

macro_rules! channel {
    ($packet:expr, $index:expr) => {
        $packet.samples[$index]
    };
}

fn main() {
    let body = [1; 24];
    let mut bytes = body.to_vec();
    bytes.push(checksum(&body));
    if let Some(packet) = Packet::parse(&bytes) {
        println!("{} {}", eeg_codec::CHANNELS, channel!(packet, 0));
    }
}
