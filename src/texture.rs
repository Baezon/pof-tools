use std::io::Read;

const MAX_DDS_PIXELS: u64 = 8192 * 8192; // 256 MiB at four bytes per pixel.

/// Decode the base level only. Glium generates mipmaps when uploading the texture.
pub fn decode_dds(reader: impl Read) -> Result<image::RgbaImage, Box<dyn std::error::Error>> {
    let mut decoder = dds::Decoder::new(reader)?;
    if !decoder.layout().is_texture() {
        return Err("expected a single 2D DDS texture".into());
    }

    // Bound the RGBA allocation before trusting dimensions from the file.
    let size = decoder.main_size();
    if size.pixels() > MAX_DDS_PIXELS {
        return Err("DDS texture exceeds the 256 MiB decoded size limit".into());
    }

    let mut image = image::RgbaImage::new(size.width, size.height);
    let view = dds::ImageViewMut::new(&mut image, size, dds::ColorFormat::RGBA_U8).ok_or("invalid DDS image dimensions")?;
    decoder.read_surface(view)?;
    Ok(image)
}

#[cfg(test)]
mod tests {
    use super::*;
    use dds::{header::Header, Format};

    #[test]
    fn preserves_alpha() {
        let mut bytes = Vec::new();
        Header::new_image(3, 1, Format::R8G8B8A8_UNORM).write(&mut bytes).unwrap();
        let pixels = [10, 20, 30, 0, 40, 50, 60, 128, 70, 80, 90, 255];
        bytes.extend_from_slice(&pixels);

        let image = decode_dds(bytes.as_slice()).unwrap();
        assert_eq!(image.as_raw(), &pixels);
    }

    #[test]
    fn rejects_oversized_texture() {
        let mut bytes = Vec::new();
        Header::new_image(8192, 8193, Format::BC7_UNORM).write(&mut bytes).unwrap();

        // A missing payload would also cause an error. Check that the size guard fired first.
        let error = decode_dds(bytes.as_slice()).unwrap_err();
        assert_eq!(error.to_string(), "DDS texture exceeds the 256 MiB decoded size limit");
    }

    #[test]
    fn decodes_bc7_base_level() {
        let mut bytes = Vec::new();
        Header::new_image(4, 4, Format::BC7_UNORM).with_mipmaps().write(&mut bytes).unwrap();
        // Mode 6 with both endpoints and p-bits set to white.
        let mut block = [0xff; 16];
        block[0] = 0xc0;
        bytes.extend_from_slice(&block);

        let image = decode_dds(bytes.as_slice()).unwrap();
        assert_eq!(image.dimensions(), (4, 4));
        assert_eq!(image.as_raw(), &[255; 64]);
    }

    #[test]
    fn decodes_legacy_dxt1() {
        let mut bytes = Vec::new();
        let header = Header::new_image(4, 4, Format::BC1_UNORM).to_dx9().unwrap();
        Header::Dx9(header).write(&mut bytes).unwrap();
        // RGB565 red and black endpoints, with all pixels selecting red.
        bytes.extend_from_slice(&[0x00, 0xf8, 0, 0, 0, 0, 0, 0]);

        let image = decode_dds(bytes.as_slice()).unwrap();
        assert!(image.pixels().all(|pixel| pixel.0 == [255, 0, 0, 255]));
    }

    #[test]
    fn rejects_truncated_blocks() {
        let mut bytes = Vec::new();
        Header::new_image(4, 4, Format::BC7_UNORM).write(&mut bytes).unwrap();
        bytes.extend_from_slice(&[0; 15]);
        assert!(decode_dds(bytes.as_slice()).is_err());
    }
}
