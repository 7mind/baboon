// A JSON integer outside the range of its type is a decode failure, never another value
// (docs/json-codecs.md, "Integer ranges").
//
// Uses the my.ok.intrange fixture (IntValues: a member of every integer type; IntKeys: a map
// keyed by every integer type); generated symbols are produced by mdl :test-gen-regular-adt.

use baboon_rs_stub::my::ok::intrange::int_keys::IntKeys;
use baboon_rs_stub::my::ok::intrange::int_values::IntValues;

// i128 holds the value below the least and the value above the greatest of every type.
struct Member {
    tpe: &'static str,
    min: i128,
    max: i128,
    value: fn(&IntValues) -> i128,
}

struct Key {
    tpe: &'static str,
    min: i128,
    max: i128,
    keys: fn(&IntKeys) -> Vec<i128>,
}

fn members() -> Vec<Member> {
    vec![
        Member { tpe: "i08", min: i8::MIN as i128, max: i8::MAX as i128, value: |v| v.vi08 as i128 },
        Member { tpe: "i16", min: i16::MIN as i128, max: i16::MAX as i128, value: |v| v.vi16 as i128 },
        Member { tpe: "i32", min: i32::MIN as i128, max: i32::MAX as i128, value: |v| v.vi32 as i128 },
        Member { tpe: "i64", min: i64::MIN as i128, max: i64::MAX as i128, value: |v| v.vi64 as i128 },
        Member { tpe: "u08", min: u8::MIN as i128, max: u8::MAX as i128, value: |v| v.vu08 as i128 },
        Member { tpe: "u16", min: u16::MIN as i128, max: u16::MAX as i128, value: |v| v.vu16 as i128 },
        Member { tpe: "u32", min: u32::MIN as i128, max: u32::MAX as i128, value: |v| v.vu32 as i128 },
        Member { tpe: "u64", min: u64::MIN as i128, max: u64::MAX as i128, value: |v| v.vu64 as i128 },
    ]
}

fn keys() -> Vec<Key> {
    vec![
        Key { tpe: "i08", min: i8::MIN as i128, max: i8::MAX as i128, keys: |v| v.mi08.keys().map(|k| *k as i128).collect() },
        Key { tpe: "i16", min: i16::MIN as i128, max: i16::MAX as i128, keys: |v| v.mi16.keys().map(|k| *k as i128).collect() },
        Key { tpe: "i32", min: i32::MIN as i128, max: i32::MAX as i128, keys: |v| v.mi32.keys().map(|k| *k as i128).collect() },
        Key { tpe: "i64", min: i64::MIN as i128, max: i64::MAX as i128, keys: |v| v.mi64.keys().map(|k| *k as i128).collect() },
        Key { tpe: "u08", min: u8::MIN as i128, max: u8::MAX as i128, keys: |v| v.mu08.keys().map(|k| *k as i128).collect() },
        Key { tpe: "u16", min: u16::MIN as i128, max: u16::MAX as i128, keys: |v| v.mu16.keys().map(|k| *k as i128).collect() },
        Key { tpe: "u32", min: u32::MIN as i128, max: u32::MAX as i128, keys: |v| v.mu32.keys().map(|k| *k as i128).collect() },
        Key { tpe: "u64", min: u64::MIN as i128, max: u64::MAX as i128, keys: |v| v.mu64.keys().map(|k| *k as i128).collect() },
    ]
}

fn member(tpe: &str) -> Member {
    members().into_iter().find(|m| m.tpe == tpe).unwrap_or_else(|| panic!("test setup: no member of {tpe}"))
}

// The 64-bit types travel as decimal strings; the decoders read the JSON-number form as well.
fn wire_forms(tpe: &str, value: i128) -> Vec<String> {
    if tpe == "i64" || tpe == "u64" {
        vec![format!("\"{value}\""), value.to_string()]
    } else {
        vec![value.to_string()]
    }
}

fn decode_values(tpe: &str, literal: &str) -> Result<IntValues, String> {
    let fields: Vec<String> = members().iter().map(|m| format!("\"v{}\":{}", m.tpe, if m.tpe == tpe { literal } else { "0" })).collect();
    IntValues::from_json(&format!("{{{}}}", fields.join(","))).map_err(|e| format!("{e:?}"))
}

fn decode_keys(tpe: &str, key: i128) -> Result<IntKeys, String> {
    let fields: Vec<String> = keys()
        .iter()
        .map(|k| format!("\"m{}\":{}", k.tpe, if k.tpe == tpe { format!("{{\"{key}\":\"v\"}}") } else { "{}".to_string() }))
        .collect();
    IntKeys::from_json(&format!("{{{}}}", fields.join(","))).map_err(|e| format!("{e:?}"))
}

// The literals that were not refused, each with what it was decoded as.
fn accepted(cases: &[(&str, String)]) -> Vec<String> {
    cases
        .iter()
        .filter_map(|(tpe, literal)| decode_values(tpe, literal).ok().map(|v| format!("{tpe}: {literal} decoded as {}", (member(tpe).value)(&v))))
        .collect()
}

#[test]
fn the_least_and_the_greatest_value_of_every_type_decode() {
    for m in members() {
        for value in [m.min, m.max] {
            let literal = &wire_forms(m.tpe, value)[0];
            let decoded = decode_values(m.tpe, literal).unwrap_or_else(|e| panic!("{}: {literal}: {e}", m.tpe));
            assert_eq!((m.value)(&decoded), value, "{}: {literal}", m.tpe);
        }
    }
}

#[test]
fn the_value_below_the_least_is_refused() {
    let cases: Vec<(&str, String)> = members().iter().flat_map(|m| wire_forms(m.tpe, m.min - 1).into_iter().map(|l| (m.tpe, l))).collect();
    assert_eq!(accepted(&cases), Vec::<String>::new());
}

#[test]
fn the_value_above_the_greatest_is_refused() {
    let cases: Vec<(&str, String)> = members().iter().flat_map(|m| wire_forms(m.tpe, m.max + 1).into_iter().map(|l| (m.tpe, l))).collect();
    assert_eq!(accepted(&cases), Vec::<String>::new());
}

// 2^32 + 1, 2^8 + 1, 2^16 + 1 and 2^64 + 1 wrap to 1 when narrowed; -1 wraps to the greatest
// value of an unsigned type.
#[test]
fn a_value_that_narrowing_would_bring_into_the_range_is_refused() {
    let cases: Vec<(&str, String)> = [
        ("i32", "4294967297"),
        ("i32", "18446744073709551617"),
        ("i08", "257"),
        ("i16", "65537"),
        ("i64", "18446744073709551617"),
        ("i64", "\"18446744073709551617\""),
        ("u08", "257"),
        ("u16", "65537"),
        ("u32", "4294967297"),
        ("u64", "18446744073709551617"),
        ("u64", "\"18446744073709551617\""),
        ("u08", "-1"),
        ("u16", "-1"),
        ("u32", "-1"),
        ("u64", "-1"),
        ("u64", "\"-1\""),
    ]
    .iter()
    .map(|(tpe, literal)| (*tpe, literal.to_string()))
    .collect();
    assert_eq!(accepted(&cases), Vec::<String>::new());
}

// The JSON-number form of a 64-bit value, which older writers produced, decodes exactly.
#[test]
fn the_number_form_of_a_64_bit_value_decodes_exactly() {
    for (tpe, literal) in [
        ("i64", "-9223372036854775808"),
        ("i64", "9223372036854775807"),
        ("i64", "9007199254740993"),
        ("u64", "9007199254740993"),
        ("u64", "18446744073709551615"),
    ] {
        let decoded = decode_values(tpe, literal).unwrap_or_else(|e| panic!("{tpe}: {literal}: {e}"));
        assert_eq!((member(tpe).value)(&decoded), literal.parse::<i128>().expect("test setup"), "{tpe}: {literal}");
    }
}

#[test]
fn the_least_and_the_greatest_map_key_of_every_type_decode() {
    for k in keys() {
        for key in [k.min, k.max] {
            let decoded = decode_keys(k.tpe, key).unwrap_or_else(|e| panic!("{}: key {key}: {e}", k.tpe));
            assert_eq!((k.keys)(&decoded), vec![key], "{}: key {key}", k.tpe);
        }
    }
}

#[test]
fn a_map_key_below_the_least_or_above_the_greatest_is_refused() {
    let accepted: Vec<String> = keys()
        .iter()
        .flat_map(|k| [k.min - 1, k.max + 1].into_iter().map(move |key| (k, key)))
        .filter_map(|(k, key)| decode_keys(k.tpe, key).ok().map(|v| format!("{}: key {key} decoded as {:?}", k.tpe, (k.keys)(&v))))
        .collect();
    assert_eq!(accepted, Vec::<String>::new());
}
