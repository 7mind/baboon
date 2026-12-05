// A JSON integer outside the range of its type is a decode failure, never another value
// (docs/json-codecs.md, "Integer ranges").
//
// Uses the my.ok.intrange fixture (IntValues: a member of every integer type; IntKeys: a map
// keyed by every integer type); generated symbols are produced by mdl :test-gen-regular-adt.

import XCTest
import Foundation
@testable import BaboonRuntime
@testable import MyOkIntrange

final class IntRangeDecodeTests: XCTestCase {

    private let ctx = BaboonCodecContext.compact

    // Decimal holds the value below the least and the value above the greatest of every type.
    private struct Member {
        let tpe: String
        let min: Decimal
        let max: Decimal
        let value: (IntValues) -> Decimal
    }

    private struct Key {
        let tpe: String
        let min: Decimal
        let max: Decimal
        let keys: (IntKeys) -> [Decimal]
    }

    private let members: [Member] = [
        Member(tpe: "i08", min: Decimal(Int8.min), max: Decimal(Int8.max), value: { Decimal($0.vi08) }),
        Member(tpe: "i16", min: Decimal(Int16.min), max: Decimal(Int16.max), value: { Decimal($0.vi16) }),
        Member(tpe: "i32", min: Decimal(Int32.min), max: Decimal(Int32.max), value: { Decimal($0.vi32) }),
        Member(tpe: "i64", min: Decimal(Int64.min), max: Decimal(Int64.max), value: { Decimal($0.vi64) }),
        Member(tpe: "u08", min: Decimal(UInt8.min), max: Decimal(UInt8.max), value: { Decimal($0.vu08) }),
        Member(tpe: "u16", min: Decimal(UInt16.min), max: Decimal(UInt16.max), value: { Decimal($0.vu16) }),
        Member(tpe: "u32", min: Decimal(UInt32.min), max: Decimal(UInt32.max), value: { Decimal($0.vu32) }),
        Member(tpe: "u64", min: Decimal(UInt64.min), max: Decimal(UInt64.max), value: { Decimal($0.vu64) }),
    ]

    private let keys: [Key] = [
        Key(tpe: "i08", min: Decimal(Int8.min), max: Decimal(Int8.max), keys: { $0.mi08.keys.map { Decimal($0) } }),
        Key(tpe: "i16", min: Decimal(Int16.min), max: Decimal(Int16.max), keys: { $0.mi16.keys.map { Decimal($0) } }),
        Key(tpe: "i32", min: Decimal(Int32.min), max: Decimal(Int32.max), keys: { $0.mi32.keys.map { Decimal($0) } }),
        Key(tpe: "i64", min: Decimal(Int64.min), max: Decimal(Int64.max), keys: { $0.mi64.keys.map { Decimal($0) } }),
        Key(tpe: "u08", min: Decimal(UInt8.min), max: Decimal(UInt8.max), keys: { $0.mu08.keys.map { Decimal($0) } }),
        Key(tpe: "u16", min: Decimal(UInt16.min), max: Decimal(UInt16.max), keys: { $0.mu16.keys.map { Decimal($0) } }),
        Key(tpe: "u32", min: Decimal(UInt32.min), max: Decimal(UInt32.max), keys: { $0.mu32.keys.map { Decimal($0) } }),
        Key(tpe: "u64", min: Decimal(UInt64.min), max: Decimal(UInt64.max), keys: { $0.mu64.keys.map { Decimal($0) } }),
    ]

    private func member(_ tpe: String) -> Member {
        members.first { $0.tpe == tpe }!
    }

    private func parse(_ s: String) throws -> Any {
        try JSONSerialization.jsonObject(with: Data(s.utf8), options: [])
    }

    // The 64-bit types travel as decimal strings; the decoders read the JSON-number form as well.
    private func wireForms(_ tpe: String, _ value: Decimal) -> [String] {
        tpe == "i64" || tpe == "u64" ? ["\"\(value)\"", "\(value)"] : ["\(value)"]
    }

    // A negative JSON number down to Int64.min is the legacy signed form of `u64` (see below), so
    // beneath the least value of `u64` the number form is refused only from there on.
    private func belowTheLeast(_ m: Member) -> [String] {
        m.tpe == "u64" ? ["\"-1\"", "\(Decimal(Int64.min) - 1)"] : wireForms(m.tpe, m.min - 1)
    }

    private func decodeValue(_ m: Member, _ literal: String) throws -> Decimal {
        let fields = members.map { "\"v\($0.tpe)\":\($0.tpe == m.tpe ? literal : "0")" }
        return m.value(try IntValues_JsonCodec.instance.decode(ctx, parse("{\(fields.joined(separator: ","))}")))
    }

    private func decodeKeys(_ k: Key, _ key: Decimal) throws -> [Decimal] {
        let fields = keys.map { "\"m\($0.tpe)\":\($0.tpe == k.tpe ? "{\"\(key)\":\"v\"}" : "{}")" }
        return k.keys(try IntKeys_JsonCodec.instance.decode(ctx, parse("{\(fields.joined(separator: ","))}")))
    }

    // The literals that were not refused, each with what it was decoded as.
    private func accepted(_ m: Member, _ literals: [String]) -> [String] {
        literals.compactMap { literal in
            guard let decoded = try? decodeValue(m, literal) else { return nil }
            return "\(m.tpe): \(literal) decoded as \(decoded)"
        }
    }

    private func acceptedKeys(_ k: Key, _ candidates: [Decimal]) -> [String] {
        candidates.compactMap { key in
            guard let decoded = try? decodeKeys(k, key) else { return nil }
            return "\(k.tpe): key \(key) decoded as \(decoded)"
        }
    }

    func testTheLeastAndTheGreatestValueOfEveryTypeDecode() throws {
        for m in members {
            for value in [m.min, m.max] {
                XCTAssertEqual(try decodeValue(m, wireForms(m.tpe, value)[0]), value, "\(m.tpe): \(value)")
            }
        }
    }

    func testTheValueBelowTheLeastIsRefused() {
        for m in members {
            XCTAssertEqual(accepted(m, belowTheLeast(m)), [])
        }
    }

    func testTheValueAboveTheGreatestIsRefused() {
        for m in members {
            XCTAssertEqual(accepted(m, wireForms(m.tpe, m.max + 1)), [])
        }
    }

    // 2^32 + 1, 2^8 + 1, 2^16 + 1 and 2^64 + 1 wrap to 1 when narrowed; -1 wraps to the greatest
    // value of an unsigned type.
    func testAValueThatNarrowingWouldBringIntoTheRangeIsRefused() {
        let cases: [(String, String)] = [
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
            ("u64", "\"-1\""),
        ]
        for (tpe, literal) in cases {
            XCTAssertEqual(accepted(member(tpe), [literal]), [])
        }
    }

    func testANumberOutOfRangeIsADecoderFailure() {
        for m in members {
            XCTAssertThrowsError(try decodeValue(m, "\(m.max + 1)")) { error in
                guard case BaboonCodecException.decoderFailure(let message, _) = error else {
                    return XCTFail("\(m.tpe): expected a decoderFailure, got \(error)")
                }
                XCTAssertTrue(message.contains("out of range"), message)
            }
        }
    }

    // A writer with a signed carrier used to produce `u64` as a signed JSON number; documents written
    // that way keep decoding (docs/json-codecs.md, "64-bit integers").
    func testANegativeNumberIsTheLegacySignedFormOfU64() throws {
        let u64 = member("u64")
        XCTAssertEqual(try decodeValue(u64, "-1"), u64.max)
        XCTAssertEqual(try decodeValue(u64, "\(Int64.min)"), Decimal(Int64.max) + 1)
    }

    // The window of the legacy form is -2^63 to -1 on the number as it is written: a number below
    // it by a fraction is not brought into it by dropping the fraction.
    func testANumberBelowTheLegacyWindowOfU64ByAFractionIsRefused() throws {
        let u64 = member("u64")
        XCTAssertEqual(accepted(u64, ["-9223372036854775808.5", "-9223372036854775808.000001", "-9223372036854775809.0"]), [])
        XCTAssertEqual(try decodeValue(u64, "-9223372036854775808.0"), Decimal(Int64.max) + 1)
        XCTAssertEqual(try decodeValue(u64, "-9223372036854775807.5"), Decimal(Int64.max) + 2)
        XCTAssertEqual(try decodeValue(u64, "-1.5"), u64.max)
        XCTAssertEqual(try decodeValue(u64, "-0.5"), 0)
    }

    // The JSON-number form of a 64-bit value, which older writers produced, decodes exactly.
    func testTheNumberFormOfA64BitValueDecodesExactly() throws {
        let cases: [(String, String)] = [
            ("i64", "-9223372036854775808"),
            ("i64", "9223372036854775807"),
            ("i64", "9007199254740993"),
            ("u64", "9007199254740993"),
            ("u64", "18446744073709551615"),
        ]
        for (tpe, literal) in cases {
            XCTAssertEqual(try decodeValue(member(tpe), literal), Decimal(string: literal), "\(tpe): \(literal)")
        }
    }

    // JSONSerialization hands a number written with a fraction or an exponent over as a double;
    // it is read as before when the type holds it and refused when it does not.
    func testANumberWithAFractionOrAnExponentKeepsToTheRange() throws {
        XCTAssertEqual(try decodeValue(member("i32"), "1e2"), 100)
        XCTAssertEqual(try decodeValue(member("u08"), "255.0"), 255)
        XCTAssertEqual(try decodeValue(member("i64"), "1e18"), Decimal(string: "1000000000000000000"))
        XCTAssertEqual(accepted(member("i32"), ["1e10"]), [])
        XCTAssertEqual(accepted(member("u08"), ["256.0", "-1.0"]), [])
        XCTAssertEqual(accepted(member("i64"), ["1e19"]), [])
        XCTAssertEqual(accepted(member("u64"), ["1e20"]), [])
    }

    func testTheLeastAndTheGreatestMapKeyOfEveryTypeDecode() throws {
        for k in keys {
            for key in [k.min, k.max] {
                XCTAssertEqual(try decodeKeys(k, key), [key], "\(k.tpe): key \(key)")
            }
        }
    }

    func testAMapKeyBelowTheLeastOrAboveTheGreatestIsRefused() {
        for k in keys {
            XCTAssertEqual(acceptedKeys(k, [k.min - 1, k.max + 1]), [])
        }
    }
}
