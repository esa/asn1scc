// The Rust side of 071_wire_test.c: the same rows, the same output. Run by v4Tests/scripts/runWireTests.sh as the main program of the
// generated crate.
#![allow(non_snake_case, non_camel_case_types, non_upper_case_globals, dead_code)]
mod t071;
mod t071Def;
use asn1rust::BitStream;
use t071::*;
use t071Def::*;

type Encode<T> = fn(&T, &mut BitStream, &mut i32, bool) -> bool;
type Decode<T> = fn(&mut T, &mut BitStream, &mut i32) -> bool;

fn run<T: Default>(encode: Encode<T>, decode: Decode<T>, message: &mut [u8]) {
    let mut v = Box::new(T::default());
    let mut err = 0;
    if !decode(&mut v, &mut BitStream::attach_buffer_no_zero(message), &mut err) {
        println!("not decoded, error code {err}");
        return;
    }
    for n in 0..=message.len() {
        let mut buf = vec![0u8; n];
        let mut s = BitStream::new(&mut buf);
        let ok = encode(&v, &mut s, &mut err, true);
        let pos = s.current_byte * 8 + s.current_bit as i64;
        let cut = decode(&mut T::default(), &mut BitStream::attach_buffer_no_zero(&mut message[..n]), &mut 0);
        println!("{n} {} {err} @{pos} {} {}", ok as u8, buf.iter().map(|x| format!("{x:02X}")).collect::<String>(), cut as u8);
    }
}

fn main() {
    let rows = std::fs::read_to_string(std::env::args().nth(1).expect("071_messages.txt")).expect("071_messages.txt");
    for line in rows.lines().filter(|l| !l.starts_with('#')) {
        println!("{line}");
        let field: Vec<&str> = line.split('|').collect();
        let mut m: Vec<u8> = (0..field[2].len() / 2).map(|i| u8::from_str_radix(&field[2][2 * i..2 * i + 2], 16).unwrap()).collect();
        macro_rules! rows {
            ($($t:ident $acn_e:ident $acn_d:ident $uper_e:ident $uper_d:ident;)*) => {
                match (field[0], field[1]) {
                    $((stringify!($t), "A") => run::<$t>($acn_e, $acn_d, &mut m),
                      (stringify!($t), _) => run::<$t>($uper_e, $uper_d, &mut m),)*
                    _ => panic!("no type {}", field[0]),
                }
            };
        }
        rows! {
            Num Num_ACN_Encode Num_ACN_Decode Num_Encode Num_Decode;
            Octs Octs_ACN_Encode Octs_ACN_Decode Octs_Encode Octs_Decode;
            Bits Bits_ACN_Encode Bits_ACN_Decode Bits_Encode Bits_Decode;
            Str Str_ACN_Encode Str_ACN_Decode Str_Encode Str_Decode;
            Lst Lst_ACN_Encode Lst_ACN_Decode Lst_Encode Lst_Decode;
            Rl Rl_ACN_Encode Rl_ACN_Decode Rl_Encode Rl_Decode;
            Oid Oid_ACN_Encode Oid_ACN_Decode Oid_Encode Oid_Decode;
            Opt Opt_ACN_Encode Opt_ACN_Decode Opt_Encode Opt_Decode;
            Cont Cont_ACN_Encode Cont_ACN_Decode Cont_Encode Cont_Decode;
            ContO ContO_ACN_Encode ContO_ACN_Decode ContO_Encode ContO_Decode;
            ContB ContB_ACN_Encode ContB_ACN_Decode ContB_Encode ContB_Decode;
            Al Al_ACN_Encode Al_ACN_Decode Al_Encode Al_Decode;
            LstAl LstAl_ACN_Encode LstAl_ACN_Decode LstAl_Encode LstAl_Decode;
            Ints Ints_ACN_Encode Ints_ACN_Decode Ints_Encode Ints_Decode;
            Flt Flt_ACN_Encode Flt_ACN_Decode Flt_Encode Flt_Decode;
            StrA StrA_ACN_Encode StrA_ACN_Decode StrA_Encode StrA_Decode;
            NtLstF NtLstF_ACN_Encode NtLstF_ACN_Decode NtLstF_Encode NtLstF_Decode;
            Two Two_ACN_Encode Two_ACN_Decode Two_Encode Two_Decode;
            Hold Hold_ACN_Encode Hold_ACN_Decode Hold_Encode Hold_Decode;
            Ext Ext_ACN_Encode Ext_ACN_Decode Ext_Encode Ext_Decode;
            Big Big_ACN_Encode Big_ACN_Decode Big_Encode Big_Decode;
        }
    }
    macro_rules! unchecked {
        ($($f:ident $t:ident $($field:ident).+ = $value:expr;)*) => {
            $({
                let mut v = $t::default();
                v.$($field).+ = $value;
                let (mut buf, mut err) = ([0u8; 100], 0);
                let mut s = BitStream::new(&mut buf);
                let ok = $f(&v, &mut s, &mut err, false);
                let field = [$(stringify!($field)),+].join(".").replace("n_count", "nCount");
                println!("{} {field} {} {err} {}", stringify!($f), ok as u8, s.overflow as u8);
            })*
        };
    }
    unchecked! {
        Cont_Encode Cont b.a = 200; Cont_Encode Cont c.a = 200; Cont_ACN_Encode Cont b.a = 200; Cont_ACN_Encode Cont c.a = 200;
        ContO_ACN_Encode ContO b.a = 200; ContB_ACN_Encode ContB b.a = 200;
        Octs_Encode Octs b.n_count = -1; Bits_Encode Bits b.n_count = -1; Lst_Encode Lst a.n_count = -5;
        Lst_ACN_Encode Lst a.n_count = -5; Cont_Encode Cont b.b.n_count = -1;
        Hold_ACN_Encode Hold exist.z = true; Hold_ACN_Encode Hold exist.o = true;
    }
    // no arc in the second value: C writes nothing for it, Rust refuses the value with the code of the component
    let (mut buf, mut err) = ([0u8; 100], 0);
    let mut v = Oid::default();
    v.b.n_count = 2;
    assert!(!Oid_Encode(&v, &mut BitStream::new(&mut buf), &mut err, false) && err == ERR_UPER_ENCODE_OID_C);
}
