#[cfg(test)]
mod tests {
    use crate::*;

    fn enc(buf: &mut [u8]) -> BitStream { BitStream::new(buf) }
    fn dec(buf: &mut [u8]) -> BitStream { BitStream::attach_buffer_no_zero(buf) }

    // ─── single bits ───

    #[test]
    fn bits_roundtrip_across_byte_boundary() {
        let pattern = [true, false, true, true, false, false, true, false, true, true, true, false];
        let mut buf = [0u8; 4];
        {
            let mut bs = enc(&mut buf);
            for &b in &pattern { bs.append_bit(b); }
        }
        assert_eq!(buf[0], 0b1011_0010);
        assert_eq!(buf[1], 0b1110_0000);
        let mut bs = dec(&mut buf);
        for (i, &b) in pattern.iter().enumerate() {
            let (v, ok) = bs.read_bit();
            assert!(ok, "read_bit {} failed", i);
            assert_eq!(v, b, "bit {} mismatch", i);
        }
    }

    #[test]
    fn append_bit_one_zero_and_peek() {
        let mut buf = [0u8; 2];
        {
            let mut bs = enc(&mut buf);
            bs.append_bit_one(); bs.append_bit_zero(); bs.append_bit_one();
        }
        assert_eq!(buf[0], 0b1010_0000);
        let mut bs = dec(&mut buf);
        assert!(bs.peek_bit());
        assert_eq!(bs.read_bit(), (true, true));
        assert!(!bs.peek_bit());
        assert_eq!(bs.read_bit(), (false, true));
        assert_eq!(bs.read_bit(), (true, true));
    }

    #[test]
    fn read_bit_past_end_fails() {
        let mut buf = [0xFFu8; 1];
        let mut bs = dec(&mut buf);
        for _ in 0..8 { assert!(bs.read_bit().1); }
        assert!(!bs.read_bit().1, "9th bit of a 1-byte stream must fail");
    }

    #[test]
    fn n_bit_zero_and_one_runs() {
        let mut buf = [0u8; 4];
        {
            let mut bs = enc(&mut buf);
            bs.append_n_bit_one(3);
            bs.append_n_bit_zero(7);
            bs.append_n_bit_one(10);
        }
        // 111 0000000 1111111111 -> 1110 0000 0011 1111 1111 0000
        assert_eq!(&buf[..3], &[0b1110_0000, 0b0011_1111, 0b1111_0000]);
        let mut bs = dec(&mut buf);
        for _ in 0..3 { assert_eq!(bs.read_bit(), (true, true)); }
        for _ in 0..7 { assert_eq!(bs.read_bit(), (false, true)); }
        for _ in 0..10 { assert_eq!(bs.read_bit(), (true, true)); }
    }

    // ─── partial bytes ───

    #[test]
    fn partial_byte_roundtrip_all_widths_unaligned() {
        for width in 1..=7u8 {
            for offset in 0..8 {
                let mut buf = [0u8; 4];
                let value = (0b1011_0110u8 >> (8 - width)) & ((1u16 << width) as u8).wrapping_sub(1);
                {
                    let mut bs = enc(&mut buf);
                    for _ in 0..offset { bs.append_bit_one(); }
                    bs.append_partial_byte(value, width, false);
                }
                let mut bs = dec(&mut buf);
                for _ in 0..offset { bs.read_bit(); }
                let (v, ok) = bs.read_partial_byte(width);
                assert!(ok, "width {} offset {} failed", width, offset);
                assert_eq!(v, value, "width {} offset {} mismatch", width, offset);
            }
        }
    }

    #[test]
    fn partial_byte_negate_complements_low_bits() {
        let mut buf = [0u8; 2];
        {
            let mut bs = enc(&mut buf);
            bs.append_partial_byte(0b101, 3, true); // !101 & 111 = 010
        }
        let mut bs = dec(&mut buf);
        assert_eq!(bs.read_partial_byte(3), (0b010, true));
    }

    #[test]
    fn read_partial_byte_past_end_fails() {
        let mut buf = [0xFFu8; 1];
        let mut bs = dec(&mut buf);
        assert_eq!(bs.read_partial_byte(5).1, true);
        assert_eq!(bs.read_partial_byte(5).1, false, "5+5 bits from a 1-byte stream must fail");
    }

    #[test]
    fn partial_byte_keeps_the_bits_after_it() {
        // a length written again over the data that follows it: 6 bits from bit 4
        let mut buf = [0xFFu8; 2];
        let mut bs = dec(&mut buf);
        bs.current_bit = 4;
        bs.append_partial_byte(0, 6, false);
        assert_eq!(buf, [0xF0, 0x3F]);
    }

    #[test]
    fn negative_numbers_of_bits_are_not_read() {
        let mut buf = [0xFFu8; 2];
        let mut bs = dec(&mut buf);
        assert!(!bs.read_bits(&mut [0; 2], -3));
        assert!(!bs.decode_non_negative_integer(-3).1);
        assert!(!crate::acn::acn_dec_int_twos_complement_const_size(&mut bs, 0).1);
    }

    // ─── bit arrays ───

    #[test]
    fn append_bits_read_bits_roundtrip_unaligned() {
        let src = [0xA5u8, 0x3C, 0xF0];
        for nbits in [1, 7, 8, 9, 15, 16, 17, 20, 24] {
            for offset in 0..8 {
                let mut buf = [0u8; 8];
                {
                    let mut bs = enc(&mut buf);
                    for _ in 0..offset { bs.append_bit_zero(); }
                    bs.append_bits(&src, nbits);
                }
                let mut bs = dec(&mut buf);
                for _ in 0..offset { bs.read_bit(); }
                let mut out = [0u8; 3];
                assert!(bs.read_bits(&mut out, nbits), "nbits {} offset {}", nbits, offset);
                // compare only the nbits that were written
                let full = (nbits / 8) as usize;
                assert_eq!(&out[..full], &src[..full], "nbits {} offset {}", nbits, offset);
                let rem = nbits % 8;
                if rem > 0 {
                    let mask = 0xFFu8 << (8 - rem);
                    assert_eq!(out[full] & mask, src[full] & mask, "nbits {} offset {} tail", nbits, offset);
                }
            }
        }
    }

    // ─── byte arrays ───

    #[test]
    fn byte_array_roundtrip_aligned() {
        for len in [1usize, 2, 3, 5] {
            let src: Vec<u8> = (0..len).map(|i| 0x11 * (i as u8 + 1)).collect();
            let mut buf = vec![0u8; len + 2];
            {
                let mut bs = enc(&mut buf);
                assert!(bs.append_byte_array(&src), "append len {}", len);
            }
            assert_eq!(&buf[..len], &src[..], "buffer content len {}", len);
            let mut bs = dec(&mut buf);
            let mut out = vec![0u8; len];
            assert!(bs.read_byte_array(&mut out), "read len {}", len);
            assert_eq!(out, src, "roundtrip len {}", len);
        }
    }

    #[test]
    fn byte_array_roundtrip_unaligned() {
        let src = [0xDEu8, 0xAD, 0xBE, 0xEF];
        for offset in 1..8 {
            let mut buf = [0u8; 8];
            {
                let mut bs = enc(&mut buf);
                for _ in 0..offset { bs.append_bit_one(); }
                assert!(bs.append_byte_array(&src), "offset {}", offset);
            }
            let mut bs = dec(&mut buf);
            for _ in 0..offset { bs.read_bit(); }
            let mut out = [0u8; 4];
            assert!(bs.read_byte_array(&mut out), "offset {}", offset);
            assert_eq!(out, src, "offset {}", offset);
        }
    }

    #[test]
    fn byte_array_into_exactly_full_buffer_aligned() {
        // Filling the buffer exactly, at bit 0, must succeed without touching
        // a byte past the end.
        let src = [0x12u8, 0x34, 0x56];
        let mut buf = [0u8; 3];
        {
            let mut bs = enc(&mut buf);
            assert!(bs.append_byte_array(&src));
        }
        assert_eq!(buf, src);
        let mut bs = dec(&mut buf);
        let mut out = [0u8; 3];
        assert!(bs.read_byte_array(&mut out));
        assert_eq!(out, src);
    }

    #[test]
    fn byte_array_overflow_is_reported_not_panicked() {
        let src = [1u8, 2, 3, 4];
        let mut buf = [0u8; 3];
        let mut bs = enc(&mut buf);
        assert!(!bs.append_byte_array(&src));
        let mut buf2 = [0u8; 3];
        let mut bs2 = dec(&mut buf2);
        let mut out = [0u8; 4];
        assert!(!bs2.read_byte_array(&mut out));
    }

    // ─── whole numbers ───

    #[test]
    fn constraint_whole_number_boundaries() {
        for &(min, max) in &[(0i64, 0), (-1, 1), (-128, 127), (0, 255), (-1000, -990), (i32::MIN as i64, i32::MAX as i64), (0, i64::MAX / 2)] {
            for &v in &[min, max, (min + max) / 2] {
                let mut buf = [0u8; 16];
                {
                    let mut bs = enc(&mut buf);
                    bs.encode_constraint_whole_number(v, min, max);
                }
                let mut bs = dec(&mut buf);
                let (d, ok) = bs.decode_constraint_whole_number(min, max);
                assert!(ok, "decode failed v={} [{}, {}]", v, min, max);
                assert_eq!(d, v, "mismatch v={} [{}, {}]", v, min, max);
            }
        }
    }

    #[test]
    fn semi_constraint_beyond_64_bits() {
        // refused by the decoder itself (a generated one also tests the lower limit afterwards)
        let decode = |last: u8, min: i64| dec(&mut [8, 0x80, 0, 0, 0, 0, 0, 0, last]).decode_semi_constraint_whole_number(min);
        assert_eq!((decode(4, -5), decode(5, -5)), ((i64::MAX, true), (0, false)));
        assert!(!decode(0, 5).1);
    }

    #[test]
    fn non_negative_integer_full_width_and_zero() {
        for &v in &[0u64, 1, 0xFF, 0x100, 0xFFFF_FFFF, 0x1_0000_0000, u64::MAX >> 1, u64::MAX] {
            let mut buf = [0u8; 16];
            let nbits = if v == 0 { 1 } else { 64 - v.leading_zeros() as i32 };
            {
                let mut bs = enc(&mut buf);
                bs.encode_non_negative_integer(v);
            }
            let mut bs = dec(&mut buf);
            let (d, ok) = bs.decode_non_negative_integer(nbits);
            assert!(ok, "v={:#x} nbits={}", v, nbits);
            assert_eq!(d, v, "v={:#x} nbits={}", v, nbits);
        }
    }

    #[test]
    fn get_length_tracks_bits_rounded_up() {
        let mut buf = [0u8; 4];
        let mut bs = enc(&mut buf);
        assert_eq!(bs.get_length(), 0);
        bs.append_bit_one();
        assert_eq!(bs.get_length(), 1);
        bs.append_n_bit_zero(7);
        assert_eq!(bs.get_length(), 1);
        bs.append_bit_one();
        assert_eq!(bs.get_length(), 2);
    }

    // ─── REAL ───

    #[test]
    fn real_bytes_near_zero() {
        // value, bytes of encode_real: the smallest number, 3 times it, the largest subnormal, the smallest normal number, 2^-1000, 1.0
        for &(v, bytes) in &[
            (f64::from_bits(1), [0x0Au8, 0x81, 0xFB, 0x9A, 0x10, 0, 0, 0, 0, 0, 0]),
            (f64::from_bits(3), [0x0A, 0x81, 0xFB, 0x9B, 0x18, 0, 0, 0, 0, 0, 0]),
            (f64::from_bits(0x000F_FFFF_FFFF_FFFF), [0x0A, 0x81, 0xFB, 0xCD, 0x1F, 0xFF, 0xFF, 0xFF, 0xFF, 0xFF, 0xFE]),
            (f64::MIN_POSITIVE, [0x0A, 0x81, 0xFB, 0xCE, 0x10, 0, 0, 0, 0, 0, 0]),
            (f64::from_bits(23 << 52), [0x0A, 0x81, 0xFB, 0xE4, 0x10, 0, 0, 0, 0, 0, 0]),
            (1.0, [0x09, 0x80, 0xCC, 0x10, 0, 0, 0, 0, 0, 0, 0]),
        ] {
            let mut buf = [0u8; 11];
            enc(&mut buf).encode_real(v);
            assert_eq!(buf, bytes, "{v:e}");
            assert_eq!(dec(&mut buf).decode_real(), (v, true), "{v:e}");
        }
        // the same limits of an f32
        for &(v, bytes) in &[
            (f32::from_bits(1), [0x06u8, 0x81, 0xFF, 0x54, 0x80, 0, 0]),
            (f32::from_bits(0x007F_FFFF), [0x06, 0x81, 0xFF, 0x6A, 0xFF, 0xFF, 0xFE]),
            (f32::MIN_POSITIVE, [0x06, 0x81, 0xFF, 0x6B, 0x80, 0, 0]),
            (1.0, [0x05, 0x80, 0xE9, 0x80, 0, 0, 0]),
        ] {
            let mut buf = [0u8; 7];
            enc(&mut buf).encode_real_fp32(v as f64);
            assert_eq!(buf, bytes, "{v:e}");
            assert_eq!(dec(&mut buf).decode_real_fp32(), (v, true), "{v:e}");
        }
    }

    #[test]
    fn real_minus_zero_is_written_as_zero() {
        // C writes 00; the decoder reads 01 43 as -0.0
        let mut buf = [0xFFu8; 4];
        let mut bs = enc(&mut buf);
        bs.encode_real(-0.0);
        bs.encode_real_fp32(-0.0);
        assert_eq!((bs.get_length(), buf), (2, [0; 4]));
        let (v, ok) = dec(&mut [0x01, 0x43]).decode_real();
        assert!(ok && v == 0.0 && v.is_sign_negative());
    }

    // ─── a buffer that is too short: the stream refuses what does not fit, then everything ───

    fn position(bs: &BitStream) -> i64 { bs.current_byte * 8 + bs.current_bit as i64 }

    #[test]
    fn writers_into_short_buffers() {
        use crate::acn::*;
        let oid = Asn1ObjectIdentifier { values: [2; OBJECT_IDENTIFIER_MAX_LENGTH], n_count: 20 };
        let big = vec![0xA5u8; 70000];
        let writers: [(&str, &dyn Fn(&mut BitStream)); 19] = [
            ("append_bit", &|bs| bs.append_bit(true)),
            ("append_n_bit_zero", &|bs| { bs.append_n_bit_zero(19); bs.append_bit_one() }),
            ("append_n_bit_one", &|bs| bs.append_n_bit_one(19)),
            ("append_byte", &|bs| bs.append_byte(0x5A, true)),
            ("append_byte0", &|bs| { bs.append_byte0(0xFF); }),
            ("append_partial_byte", &|bs| bs.append_partial_byte(0x15, 5, false)),
            ("append_bits", &|bs| bs.append_bits(&[0xFF, 0x81, 0xFE], 23)),
            ("append_byte_array", &|bs| { bs.append_byte_array(&[1, 2, 3, 0xFF]); }),
            ("constraint_pos", &|bs| bs.encode_constraint_pos_whole_number(1, 0, u64::MAX)),
            ("unconstrained", &|bs| bs.encode_unconstrained_whole_number(-70000)),
            ("semi_constraint", &|bs| bs.encode_semi_constraint_whole_number(i64::MAX, i64::MIN)),
            ("real", &|bs| bs.encode_real(f64::from_bits(1))),
            ("octet_string", &|bs| { bs.octet_string_encode(&[9, 8, 7], 3, 0, 10); }),
            ("octet_string, fragments", &|bs| { bs.octet_string_encode(&big, 70000, 0, 70000); }),
            ("bit_string, fragments", &|bs| { bs.bit_string_encode(&big, 70001, 0, 70001); }),
            ("containing_octets", &|bs| { bs.encode_containing_octets(&big, 17 * 8192 + 3, 20000); }),
            ("oid", &|bs| { oid.uper_encode(bs); }),
            ("align", &|bs| { bs.append_bit_one(); acn_align_to_next_dword(bs, true); bs.append_bit_one() }),
            ("acn", &|bs| {
                acn_enc_int_bcd_var_size_null_terminated(bs, 1234);
                acn_enc_sint_ascii_const_size(bs, -77, 5);
                acn_enc_real_ieee754_32_little_endian(bs, 3.5);
                acn_enc_int_twos_complement_const_size(bs, -5, 12);
                acn_enc_string_ascii_null_terminated(bs, 5, 0, b"abc\0\0\0")
            }),
        ];
        for (name, write) in writers {
            for offset in 0..8 {
                let mut full = vec![0u8; 80000];
                let mut bs = enc(&mut full);
                bs.append_n_bit_one(offset);
                write(&mut bs);
                assert!(!bs.overflow, "{name}");
                let len = bs.get_length() as usize;
                assert!((0..len).step_by(1 + len / 20).all(|n| {
                    let mut buf = vec![0u8; n];
                    let mut bs = enc(&mut buf);
                    bs.append_n_bit_one(offset);
                    write(&mut bs);
                    let pos = position(&bs);
                    // nothing more is written, also what would fit
                    bs.append_bit_one();
                    bs.append_n_bit_zero(1);
                    bs.append_n_bit_one(1);
                    bs.append_partial_byte(1, 1, false);
                    bs.append_byte_array(&[]);
                    acn_align_to_next_byte(&mut bs, true);
                    let frozen = bs.overflow && position(&bs) == pos && pos <= n as i64 * 8;
                    // the buffer holds the first `pos` bits of the full encoding and zeros after them
                    let bit = |b: &[u8], i: i64| b[(i / 8) as usize] >> (7 - i % 8) & 1;
                    frozen && (0..n as i64 * 8).all(|i| bit(&buf, i) == if i < pos { bit(&full, i) } else { 0 })
                }), "{name}, offset {offset}");
            }
        }
    }

    #[test]
    fn encode_result_and_its_error_code() {
        let mut buf = [0u8; 1];
        let mut bs = enc(&mut buf);
        let result = |bs: &BitStream, ret: bool, mut err: i32| (bs.encode_result(ret, &mut err), err);
        assert_eq!(result(&bs, true, 0), (true, 0));
        assert_eq!(result(&bs, false, 7), (false, 7));
        assert!(!bs.octet_string_encode_no_length(&[1, 2], 2));
        assert_eq!(result(&bs, true, 0), (false, -1));
        assert_eq!(result(&bs, false, 0), (false, -1));
        assert_eq!(result(&bs, false, 7), (false, 7), "a code of the encoder is kept");
        let mut other = [0u8; 2];
        bs.attach_buffer(&mut other);
        assert!(bs.append_byte0(1), "a new buffer clears the flag");
    }

    #[test]
    fn values_outside_their_range_are_refused() {
        // without the constraint check of the generated encoders: a negative number of leading bits moved the position back
        let writers: [&dyn Fn(&mut BitStream); 9] = [
            &|bs| bs.append_n_bit_zero(-1),
            &|bs| bs.append_n_bit_one(-9),
            &|bs| bs.append_bits(&[0], -9),
            &|bs| bs.append_bits(&[0], 9),
            &|bs| { bs.octet_string_encode_no_length(&[0; 4], -1i32 as usize); },
            &|bs| bs.encode_constraint_whole_number(1000, -100, 100),
            &|bs| crate::acn::acn_enc_int_twos_complement_const_size(bs, -20000, 12),
            &|bs| { bs.encode_containing_octets(&[0; 4], 25, 3); },
            &|bs| { bs.encode_containing_bits(&[0; 4], 25, 24); },
        ];
        for (i, write) in writers.iter().enumerate() {
            let mut buf = [0u8; 8];
            let mut bs = enc(&mut buf);
            bs.append_n_bit_one(11);
            write(&mut bs);
            bs.append_byte(0xFF, false);
            assert!(bs.overflow && position(&bs) == 11, "writer {i}");
            assert_eq!(buf, [0xFF, 0xE0, 0, 0, 0, 0, 0, 0], "writer {i}");
        }
    }

    #[test]
    fn push_callback_gets_every_chunk() {
        // appends the chunk to the Vec behind the user parameter and leaves the old octets in the buffer
        fn push(bs: &mut BitStream, prm: *mut u8) {
            unsafe { (*(prm as *mut Vec<u8>)).extend_from_slice(bs.buf) }
        }
        fn write(bs: &mut BitStream) {
            bs.append_n_bit_one(13);
            bs.append_n_bit_zero(70);
            bs.append_byte_array(&[1, 2, 3, 4, 5, 6, 7, 0xFF]);
            bs.append_n_bit_zero(3);
            bs.octet_string_encode_no_length(&[8, 9, 10, 11, 12], 5);
            bs.append_partial_byte(5, 3, false);
        }
        let mut plain = [0u8; 40];
        let mut bs = enc(&mut plain);
        write(&mut bs);
        let len = bs.get_length() as usize;
        for size in 1..=9 {
            let mut message: Vec<u8> = Vec::new();
            let mut chunk = vec![0u8; size];
            let mut bs = enc(&mut chunk);
            bs.push_data = Some(push);
            bs.push_data_prm = &mut message as *mut Vec<u8> as *mut u8;
            write(&mut bs);
            assert!(!bs.overflow);
            let rest = bs.get_length() as usize;
            message.extend_from_slice(&chunk[..rest]);
            assert_eq!(message, plain[..len], "chunks of {size}");
        }
        let mut none = [0u8; 0];
        let mut bs = enc(&mut none);
        bs.push_data = Some(push);
        bs.append_n_bit_zero(0);
        assert!(!bs.overflow);
        write(&mut bs);
        assert!(bs.overflow, "no room at all");
    }

    #[test]
    fn object_identifier_validity() {
        let oid = |arcs: &[u64], n_count: i32| {
            let mut v = Asn1ObjectIdentifier::init();
            v.values[..arcs.len()].copy_from_slice(arcs);
            v.n_count = n_count;
            v
        };
        let max = u64::MAX;
        for (v, valid, relative) in [
            (oid(&[2, max - 80], 2), true, true), (oid(&[2, max - 79], 2), false, true), (oid(&[1, 39], 2), true, true),
            (oid(&[1, 40], 2), false, true), (oid(&[3, 1], 2), false, true), (oid(&[1], 1), false, true),
            (oid(&[], 0), false, false), (oid(&[1; 20], 20), true, true), (oid(&[1; 20], 21), false, false),
        ] {
            assert_eq!((ObjectIdentifier_isValid(v), RelativeOID_isValid(v)), (valid, relative), "{v:?}");
            // the encoders write what is valid
            let mut buf = [0u8; 200];
            assert_eq!((v.uper_encode(&mut enc(&mut buf)), v.relative_uper_encode(&mut enc(&mut buf))), (valid, relative), "{v:?}");
        }
    }

    // ─── helpers ───

    #[test]
    fn uint2int_sign_extends_every_width() {
        for width in 1..=8i32 {
            let bits = width * 8;
            let min: i64 = if bits == 64 { i64::MIN } else { -(1i64 << (bits - 1)) };
            let max: i64 = if bits == 64 { i64::MAX } else { (1i64 << (bits - 1)) - 1 };
            for &v in &[min, -1, 0, 1, max] {
                let u = int2uint(v) & if bits == 64 { u64::MAX } else { (1u64 << bits) - 1 };
                assert_eq!(uint2int(u, width), v, "width {} v {}", width, v);
            }
        }
        assert_eq!(uint2int(0xFF, 0), 0);
        assert_eq!(uint2int(0xFF, 9), 0);
    }

    #[test]
    fn bit_string_equal_ignores_trailing_bits() {
        assert!(bit_string_equal(3, &[0b1010_0000], &[0b1011_1111]));
        assert!(!bit_string_equal(4, &[0b1010_0000], &[0b1011_1111]));
        assert!(bit_string_equal(16, &[0xAA, 0x55], &[0xAA, 0x55]));
        assert!(!bit_string_equal(16, &[0xAA, 0x55], &[0xAA, 0x54]));
        assert!(!bit_string_equal(8, &[0xAA], &[0xAA, 0x00]), "length mismatch is unequal");
    }

    #[test]
    fn searches_and_strings() {
        let arr = [-5i64, -1, 0, 3, 8, 13];
        for (i, &v) in arr.iter().enumerate() {
            assert_eq!(binary_search(&arr, v), i as i32);
            assert_eq!(linear_search(&arr, v), i as i32);
        }
        assert_eq!(binary_search(&arr, 4), -1);
        assert_eq!(linear_search(&arr, 4), -1);
        assert_eq!(binary_search(&[], 1), -1);

        let mut s = [0xFFu8; 6];
        set_string(&mut s, "abc");
        assert_eq!(s, [b'a', b'b', b'c', 0, 0, 0]);
        assert!(ia5_string_equal_str(&s, "abc"));
        assert!(!ia5_string_equal_str(&s, "abcd"));
        assert!(ia5_string_equal(&s, b"abc\0zz"));
        set_string(&mut s, "toolongstring");
        assert_eq!(&s, b"toolon");
    }

    // ─── general length (X.691 10.9): only the layouts an encoder writes (Issue 154) ───

    /// header octets / two-octet lengths, each followed by its units (octets, zero) in one buffer
    fn general_length_stream(parts: &[(u32, usize)]) -> Vec<u8> {
        let mut v = Vec::new();
        for &(h, n) in parts {
            if h > 0xFF { v.push((h >> 8) as u8); }
            v.push(h as u8);
            v.extend(std::iter::repeat(0u8).take(n));
        }
        v.extend([0u8; 8]);
        v
    }

    #[test]
    fn general_length_accepts_canonical_fragments() {
        let mut arr = vec![0u8; 32768];
        for parts in [vec![(0xC2, 32768), (0x00, 0)], vec![(0xC1, 16384), (0x02, 2)],
                      vec![(0xC1, 16384), (0x8080, 128)], vec![(0x8080, 128)], vec![(0x7F, 127)]] {
            let mut buf = general_length_stream(&parts);
            let total: usize = parts.iter().map(|p| p.1).sum();
            let headers: usize = parts.iter().map(|p| if p.0 > 0xFF { 2 } else { 1 }).sum();
            let mut bs = dec(&mut buf);
            let (n, ok) = bs.decode_general_length(&mut arr, 32768, 8);
            assert!(ok, "{:x?} rejected", parts);
            assert_eq!(n as usize, total);
            assert_eq!(bs.current_byte as usize, total + headers);
        }
    }

    #[test]
    fn general_length_accepts_a_fragment_after_c4() {
        // after a 64K fragment (C4) another fragment header may follow (X.691 10.9.3.8.1)
        let mut arr = vec![0u8; 81920];
        let mut buf = general_length_stream(&[(0xC4, 65536), (0xC1, 16384), (0x00, 0)]);
        let mut bs = dec(&mut buf);
        let (n, ok) = bs.decode_general_length(&mut arr, 81920, 8);
        assert!(ok);
        assert_eq!(n, 81920);
        assert_eq!(bs.current_byte, 81923);
    }

    #[test]
    fn general_length_rejects_non_canonical_fragments() {
        let mut arr = vec![0u8; 32768];
        // (1) a fragment header after a fragment of 16K .. 48K units: rejected right after that header
        let mut arr80 = vec![0u8; 81920];
        for (parts, max, at) in [(vec![(0xC1, 16384), (0xC1, 16384), (0x00, 0)], 32768, 16386),
                                 (vec![(0xC2, 32768), (0xC1, 16384), (0x00, 0)], 81920, 32770)] {
            let mut buf = general_length_stream(&parts);
            let mut bs = dec(&mut buf);
            let (_, ok) = bs.decode_general_length(&mut arr80[..], max, 8);
            assert!(!ok, "{:x?} accepted", parts);
            assert_eq!(bs.current_byte, at, "{:x?}", parts);
        }
        // (2) a two-octet length below 128: rejected right after its second octet
        let mut buf = general_length_stream(&[(0x8005, 5)]);
        let mut bs = dec(&mut buf);
        assert!(!bs.decode_general_length(&mut arr, 32768, 8).1);
        assert_eq!(bs.current_byte, 2);
    }
}
