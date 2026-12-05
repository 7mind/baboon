package baboon.runtime.shared;

import com.fasterxml.jackson.databind.JsonNode;

import java.math.BigDecimal;
import java.math.BigInteger;

public interface BaboonJsonCodec<T> extends BaboonCodecData {
    JsonNode encode(BaboonCodecContext ctx, T value);
    T decode(BaboonCodecContext ctx, JsonNode wire);

    // A JSON number outside the range of its type is a decoding failure, never another value
    // (docs/json-codecs.md, "Integer ranges"). `u08`, `u16` and `u32` are carried in the next wider
    // signed type, `u64` in a `long`, two's-complement preserving.
    static byte decodeI08(JsonNode wire) {
        return (byte) integer(wire, Byte.MIN_VALUE, Byte.MAX_VALUE, "i08");
    }

    static short decodeI16(JsonNode wire) {
        return (short) integer(wire, Short.MIN_VALUE, Short.MAX_VALUE, "i16");
    }

    static int decodeI32(JsonNode wire) {
        return (int) integer(wire, Integer.MIN_VALUE, Integer.MAX_VALUE, "i32");
    }

    static long decodeI64(JsonNode wire) {
        return wire.isTextual() ? Long.parseLong(wire.textValue()) : integer(wire, Long.MIN_VALUE, Long.MAX_VALUE, "i64");
    }

    static short decodeU08(JsonNode wire) {
        return (short) integer(wire, 0, unsignedMax(Byte.SIZE), "u08");
    }

    static int decodeU16(JsonNode wire) {
        return (int) integer(wire, 0, unsignedMax(Short.SIZE), "u16");
    }

    static long decodeU32(JsonNode wire) {
        return integer(wire, 0, unsignedMax(Integer.SIZE), "u32");
    }

    static long decodeU64(JsonNode wire) {
        if (wire.isTextual()) {
            return Long.parseUnsignedLong(wire.textValue());
        }
        if (wire.isNumber()) {
            // A writer with a signed carrier used to produce `u64` as a signed JSON number, so a negative
            // number down to Long.MIN_VALUE is that legacy form (docs/json-codecs.md, "64-bit integers").
            // It is judged before a fraction is dropped: dropping one must not bring a number in.
            BigDecimal held = held(wire, "u64");
            BigInteger value = held.toBigInteger();
            if (held.compareTo(BigDecimal.valueOf(Long.MIN_VALUE)) < 0 || value.bitLength() > Long.SIZE) {
                throw outOfRange("u64", wire.asText());
            }
            return value.longValue();
        }
        return wire.longValue();
    }

    static short decodeKeyU08(String key) {
        short value = Short.parseShort(key);
        if (value < 0 || value > unsignedMax(Byte.SIZE)) {
            throw outOfRange("u08", key);
        }
        return value;
    }

    static int decodeKeyU16(String key) {
        int value = Integer.parseInt(key);
        if (value < 0 || value > unsignedMax(Short.SIZE)) {
            throw outOfRange("u16", key);
        }
        return value;
    }

    static long decodeKeyU32(String key) {
        long value = Long.parseLong(key);
        if (value < 0 || value > unsignedMax(Integer.SIZE)) {
            throw outOfRange("u32", key);
        }
        return value;
    }

    private static long unsignedMax(int bits) {
        return (1L << bits) - 1;
    }

    // A node that is not a number is left to the accessor of the caller, as before.
    // The integer a JSON number stands for, held to the range of its type. A node that is no number
    // is left to `longValue()`, as it was.
    private static long integer(JsonNode wire, long min, long max, String tpe) {
        if (!wire.isNumber()) {
            return wire.longValue();
        }
        // A fraction is dropped, as `intValue()` and `longValue()` drop it.
        BigInteger value = held(wire, tpe).toBigInteger();
        if (value.bitLength() >= Long.SIZE || value.longValue() < min || value.longValue() > max) {
            throw outOfRange(tpe, wire.asText());
        }
        return value.longValue();
    }

    // The number a node holds, digit for digit. For a double that is its binary value:
    // `decimalValue()` and `bigIntegerValue()` give the shortest decimal that names the double,
    // which is another number. A double at or beyond 2^63 in magnitude is not read at all: it is
    // also what the parser made of the literals beside it, those inside a 64-bit type and those
    // outside it alike (2^63 of 9223372036854775807.0), and nothing tells which one was written.
    private static BigDecimal held(JsonNode wire, String tpe) {
        if (wire.isFloatingPointNumber() && !wire.isBigDecimal()) {
            double value = wire.doubleValue();
            // NaN fails the comparison as well.
            if (!(Math.abs(value) < 0x1p63)) {
                throw new BaboonCodecException.DecoderFailure(tpe + " out of range: the JSON number " + wire.asText() + " is beyond the 64-bit integers that are read exactly");
            }
            return new BigDecimal(value);
        }
        return wire.decimalValue();
    }

    private static BaboonCodecException.DecoderFailure outOfRange(String tpe, String value) {
        return new BaboonCodecException.DecoderFailure(tpe + " out of range: " + value);
    }

    abstract class Base<T> implements BaboonJsonCodec<T> {
    }

    abstract class BaseGenerated<T> implements BaboonJsonCodec<T> {
    }

    abstract class BaseGeneratedAdt<T> implements BaboonJsonCodec<T> {
    }

    abstract class NoEncoder<T> implements BaboonJsonCodec<T> {
        @Override
        public JsonNode encode(BaboonCodecContext ctx, T value) {
            throw new UnsupportedOperationException("Encoding not supported for deprecated version");
        }
    }

    abstract class NoEncoderGenerated<T> implements BaboonJsonCodec<T> {
        @Override
        public JsonNode encode(BaboonCodecContext ctx, T value) {
            throw new UnsupportedOperationException("Encoding not supported for deprecated version");
        }
    }

    abstract class NoEncoderGeneratedAdt<T> implements BaboonJsonCodec<T> {
        @Override
        public JsonNode encode(BaboonCodecContext ctx, T value) {
            throw new UnsupportedOperationException("Encoding not supported for deprecated version");
        }
    }
}
