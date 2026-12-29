// The ACN and uPER rows of 070_messages.txt decoded with the generated Rust code; prints what 070_wire_test.c prints. The XER rows are
// printed as they are (the Rust XER decoders are not tested). Run by v4Tests/scripts/runWireTests.sh as the main program of the generated crate.
#![allow(non_snake_case, non_camel_case_types, non_upper_case_globals, dead_code)]
mod t070;
mod t070Def;
use asn1rust::BitStream;
use t070::*;
use t070Def::*;

fn hex(b: &[u8]) -> String {
    b.iter().map(|x| format!("{x:02X}")).collect()
}

fn real(v: f64) -> String {
    if v.is_nan() { "nan".to_string() } else { format!("{:016X}", v.to_bits()) }
}

fn inner(v: &Inner) -> String {
    format!("{},{}", v.a, hex(&v.b.arr[..v.b.n_count as usize]))
}

fn decode(name: &str, enc: &str, data: &mut [u8]) -> Option<String> {
    let mut s = BitStream::attach_buffer_no_zero(data);
    let mut err = 0;
    // one line per type: its decoder for each encoding, and how a value is printed
    macro_rules! rows {
        ($($t:ident $acn:ident $uper:ident $v:ident $print:expr;)*) => {
            match name {
                $(stringify!($t) => {
                    let mut $v = $t::default();
                    let ok = if enc == "A" { $acn(&mut $v, &mut s, &mut err) } else { $uper(&mut $v, &mut s, &mut err) };
                    ok.then(|| $print)
                })*
                _ => panic!("no type {name}"),
            }
        };
    }
    let value = rows! {
        StrExt StrExt_ACN_Decode StrExt_Decode v format!("{},{}", hex(&v.s.arr[..v.s.len()]), v.t);
        StrExtS StrExtS_ACN_Decode StrExtS_Decode v format!("{},{}", hex(&v.s.arr[..v.s.len()]), v.t);
        StrExtC StrExtC_ACN_Decode StrExtC_Decode v format!("{},{}", hex(&v.s.arr[..v.s.len()]), v.t);
        StrExt7 StrExt7_ACN_Decode StrExt7_Decode v format!("{},{}", hex(&v.s.arr[..v.s.len()]), v.t);
        StrExt64 StrExt64_ACN_Decode StrExt64_Decode v format!("{},{}", hex(&v.s.arr[..v.s.len()]), v.t);
        StrExtCS StrExtCS_ACN_Decode StrExtCS_Decode v format!("{},{}", hex(&v.s.arr[..v.s.len()]), v.t);
        StrNt StrNt_ACN_Decode StrNt_Decode v format!("{},{}", hex(&v.s.arr[..v.s.len()]), v.t);
        StrNt2 StrNt2_ACN_Decode StrNt2_Decode v format!("{},{}", hex(&v.s.arr[..v.s.len()]), v.t);
        NtOct NtOct_ACN_Decode NtOct_Decode v format!("{},{}", v.v.arr[..v.v.n_count as usize].iter().map(|x| format!("{x:02X}")).collect::<String>(), v.t);
        NtLst NtLst_ACN_Decode NtLst_Decode v format!("{},{}", v.v.arr[..v.v.n_count as usize].iter().map(|x| format!("{x:02X}")).collect::<String>(), v.t);
        NtOctF NtOctF_ACN_Decode NtOctF_Decode v format!("{},{}", v.v.arr[..2].iter().map(|x| format!("{x:02X}")).collect::<String>(), v.t);
        NtLstF NtLstF_ACN_Decode NtLstF_Decode v format!("{},{}", v.v.arr[..2].iter().map(|x| format!("{x:02X}")).collect::<String>(), v.t);
        NtBitF NtBitF_ACN_Decode NtBitF_Decode v format!("{},{}", v.v.arr[..2].iter().map(|x| format!("{x:02X}")).collect::<String>(), v.t);
        BcdNt BcdNt_ACN_Decode BcdNt_Decode v v.to_string();
        AscNt AscNt_ACN_Decode AscNt_Decode v v.to_string();
        AscNt2 AscNt2_ACN_Decode AscNt2_Decode v v.to_string();
        AscNtS AscNtS_ACN_Decode AscNtS_Decode v v.to_string();
        AscNtR AscNtR_ACN_Decode AscNtR_Decode v v.to_string();
        AscFxS AscFxS_ACN_Decode AscFxS_Decode v v.to_string();
        BlTF BlTF_ACN_Decode BlTF_Decode v (v as u8).to_string();
        BlTF9 BlTF9_ACN_Decode BlTF9_Decode v (v as u8).to_string();
        OptB OptB_ACN_Decode OptB_Decode v format!("{},{}", if v.exist.x { v.x.to_string() } else { "-".to_string() }, v.t);
        Cont Cont_ACN_Decode Cont_Decode v format!("{},{},{},{}", v.a as u8, inner(&v.b), inner(&v.c), v.d);
        ContO ContO_ACN_Decode ContO_Decode v format!("{},{},{}", v.a, inner(&v.b), v.c);
        ContB ContB_ACN_Decode ContB_Decode v format!("{},{},{}", v.a, inner(&v.b), v.c);
        LstAl LstAl_ACN_Decode LstAl_Decode v format!("{},{}", v.a, v.b.arr[..v.b.n_count as usize].iter().map(|x| format!("{x:02X}")).collect::<String>());
        LstAlW LstAlW_ACN_Decode LstAlW_Decode v format!("{},{}", v.a, v.b.arr[..v.b.n_count as usize].iter().map(|x| format!("{x:02X}")).collect::<String>());
        RlB32 RlB32_ACN_Decode RlB32_Decode v real(v);
        RlL32 RlL32_ACN_Decode RlL32_Decode v real(v);
        RlB64 RlB64_ACN_Decode RlB64_Decode v real(v);
        RlL64 RlL64_ACN_Decode RlL64_Decode v real(v);
        Rl Rl_ACN_Decode Rl_Decode v real(v);
        SemiP SemiP_ACN_Decode SemiP_Decode v v.to_string();
        SemiS SemiS_ACN_Decode SemiS_Decode v v.to_string();
        Unc Unc_ACN_Decode Unc_Decode v v.to_string();
    };
    value.map(|v| format!("{v} @{}", s.current_byte * 8 + s.current_bit as i64))
}

fn main() {
    let rows = std::fs::read_to_string(std::env::args().nth(1).expect("070_messages.txt")).expect("070_messages.txt");
    for line in rows.lines() {
        let field: Vec<&str> = line.split('|').collect();
        if line.starts_with('#') || field[1] == "X" {
            println!("{line}");
            continue;
        }
        let mut data: Vec<u8> = (0..field[2].len() / 2).map(|i| u8::from_str_radix(&field[2][2 * i..2 * i + 2], 16).unwrap()).collect();
        let value = decode(field[0], field[1], &mut data).unwrap_or("REFUSED".to_string());
        println!("{}|{}|{}|{}", field[0], field[1], field[2], value);
    }
}
