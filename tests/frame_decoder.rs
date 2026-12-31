#![cfg(feature = "std")]

use gif::streaming_decoder::FrameDecoder;
use gif::{ColorOutput, DecodeOptions, DecodingError, Frame};

fn decode(frame: &mut Frame<'_>, output: ColorOutput) -> Result<(), DecodingError> {
    let mut options = DecodeOptions::new();
    options.set_color_output(output);
    FrameDecoder::new(options).decode_lzw_encoded_frame(frame)
}

/// The LZW stream has a valid end code, but holds only one of the four pixels
#[test]
fn end_code_before_all_pixels() {
    for output in [ColorOutput::Indexed, ColorOutput::RGBA] {
        for interlaced in [false, true] {
            let mut frame = Frame {
                width: 2,
                height: 2,
                interlaced,
                // minimum code size 2, then the codes: clear, 0, end
                buffer: vec![2, 0x44, 0x01].into(),
                ..Frame::default()
            };
            let result = decode(&mut frame, output);
            assert!(
                matches!(result, Err(DecodingError::Truncated)),
                "{output:?} interlaced={interlaced}: {result:?}"
            );
        }
    }
}
