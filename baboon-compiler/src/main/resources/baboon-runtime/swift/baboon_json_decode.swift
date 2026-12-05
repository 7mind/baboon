import Foundation

// --- JSON decode helpers (GitHub 7mind/baboon#106) ---
//
// Generated JSON decoders read untrusted input through these helpers. A missing required field,
// a value of the wrong JSON type, an unparsable string (number, uuid, map key) or a duplicate
// decoded map key throws `BaboonCodecException.decoderFailure` — never a force-cast or
// force-unwrap trap. `what` names the decoded location (`Type.field`) for the error message.

public enum BaboonJsonDecode {
    public static func field(_ obj: [String: Any], _ name: String, _ owner: String) throws -> Any {
        guard let value = obj[name] else {
            throw failure("\(owner): missing required field '\(name)'")
        }
        return value
    }

    public static func bool(_ wire: Any, _ what: String) throws -> Bool {
        guard let v = wire as? Bool else { throw mismatch(wire, "bool", what) }
        return v
    }

    public static func number(_ wire: Any, _ what: String) throws -> NSNumber {
        guard let v = wire as? NSNumber else { throw mismatch(wire, "number", what) }
        return v
    }

    public static func string(_ wire: Any, _ what: String) throws -> String {
        guard let v = wire as? String else { throw mismatch(wire, "string", what) }
        return v
    }

    public static func array(_ wire: Any, _ what: String) throws -> [Any] {
        guard let v = wire as? [Any] else { throw mismatch(wire, "array", what) }
        return v
    }

    public static func object(_ wire: Any, _ what: String) throws -> [String: Any] {
        guard let v = wire as? [String: Any] else { throw mismatch(wire, "object", what) }
        return v
    }

    /// A JSON number as an integer of type `T`. A value outside the range of `T` throws: it is
    /// never narrowed into the range (docs/json-codecs.md, "Integer ranges").
    public static func integer<T: FixedWidthInteger>(_ wire: Any, _ what: String, _ type: T.Type) throws -> T {
        let n = try number(wire, what)
        guard let v = exact(n, type) else { throw outOfRange(n, what, type) }
        return v
    }

    /// `i64` wire form: a decimal string (canonical) or a JSON number (legacy).
    public static func int64(_ wire: Any, _ what: String) throws -> Int64 {
        if let s = wire as? String { return try parse(s, what, Int64.self) }
        return try integer(wire, what, Int64.self)
    }

    /// `u64` wire form: a decimal string (canonical) or a JSON number (legacy). A writer with a
    /// signed carrier used to produce `u64` as a signed JSON number, so a negative number down to
    /// `Int64.min` is that legacy form (docs/json-codecs.md, "64-bit integers"). It is judged on
    /// the number as written: dropping a fraction must not bring a number below `Int64.min` in.
    public static func uint64(_ wire: Any, _ what: String) throws -> UInt64 {
        if let s = wire as? String { return try parse(s, what, UInt64.self) }
        let n = try number(wire, what)
        if let v = exact(n, UInt64.self) { return v }
        if !isBelowInt64(n), let legacy = exact(n, Int64.self) { return UInt64(bitPattern: legacy) }
        throw outOfRange(n, what, UInt64.self)
    }

    /// Whether `n`, with its fraction, is less than `Int64.min`. Only a decimal can be so by less
    /// than one: a double has no fraction at that magnitude.
    private static func isBelowInt64(_ n: NSNumber) -> Bool {
        if let decimal = n as? NSDecimalNumber {
            return decimal.decimalValue < Decimal(Int64.min)
        }
        return n.doubleValue < Double(Int64.min)
    }

    /// The value of `n` as a `T`, or nil when `T` cannot hold it. JSONSerialization yields an
    /// integer-typed number for an integer literal that fits a 64-bit carrier and a decimal, which
    /// keeps every digit, for the other integer literals; the remaining numbers are doubles. A
    /// fraction is truncated toward zero as before.
    private static func exact<T: FixedWidthInteger>(_ n: NSNumber, _ type: T.Type) -> T? {
        if let decimal = n as? NSDecimalNumber {
            return T(String(decimal.stringValue.prefix { $0 != "." }))
        }
        switch UInt8(truncatingIfNeeded: n.objCType.pointee) {
        case UInt8(ascii: "d"), UInt8(ascii: "f"):
            return T(exactly: n.doubleValue.rounded(.towardZero))
        case UInt8(ascii: "Q"):
            return T(exactly: n.uint64Value)
        default:
            return T(exactly: n.int64Value)
        }
    }

    /// `f128` wire form: a decimal string (canonical) or a JSON number.
    public static func decimal(_ wire: Any, _ what: String) throws -> BaboonDecimal {
        if let s = wire as? String { return BaboonDecimal(s) }
        return BaboonDecimal(String(describing: try number(wire, what)))
    }

    public static func uuid(_ wire: Any, _ what: String) throws -> UUID {
        let s = try string(wire, what)
        guard let v = UUID(uuidString: s) else { throw failure("\(what): malformed uuid '\(s)'") }
        return v
    }

    /// Parses a builtin scalar from its string form (map keys, string-encoded 64-bit integers).
    public static func parse<T: LosslessStringConvertible>(_ s: String, _ what: String, _ type: T.Type) throws -> T {
        guard let v = T(s) else { throw failure("\(what): malformed key '\(s)' for \(T.self)") }
        return v
    }

    /// Builds a map from decoded entries; two JSON keys that decode to the same key throw.
    public static func dictionary<K: Hashable, V>(_ entries: [(K, V)], _ what: String) throws -> [K: V] {
        var result = [K: V](minimumCapacity: entries.count)
        for (key, value) in entries {
            if result.index(forKey: key) != nil {
                throw failure("\(what): duplicate map key \(key)")
            }
            result[key] = value
        }
        return result
    }

    private static func outOfRange<T>(_ n: NSNumber, _ what: String, _ type: T.Type) -> BaboonCodecException {
        return failure("\(what): \(n) out of range for \(T.self)")
    }

    private static func mismatch(_ wire: Any, _ expected: String, _ what: String) -> BaboonCodecException {
        let actual = wire is NSNull ? "null" : String(describing: type(of: wire))
        return failure("\(what): expected \(expected), got \(actual)")
    }

    private static func failure(_ message: String) -> BaboonCodecException {
        return BaboonCodecException.decoderFailure(message, nil)
    }
}
