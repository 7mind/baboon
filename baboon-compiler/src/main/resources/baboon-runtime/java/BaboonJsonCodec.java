package baboon.runtime.shared;

import com.fasterxml.jackson.databind.JsonNode;

import java.math.BigInteger;

public interface BaboonJsonCodec<T> extends BaboonCodecData {
    JsonNode encode(BaboonCodecContext ctx, T value);
    T decode(BaboonCodecContext ctx, JsonNode wire);

    // A JSON number outside the range of its type is a decoding failure, never another value
    // (docs/json-codecs.md, "Integer ranges"). `u08`, `u16` and `u32` are carried in the next wider
    // signed type, `u64` in a `long`, two's-complement preserving.
    static byte decodeI08(JsonNode wire) {
        return (byte) inRange(wire, Byte.MIN_VALUE, Byte.MAX_VALUE, "i08").intValue();
    }

    static short decodeI16(JsonNode wire) {
        return (short) inRange(wire, Short.MIN_VALUE, Short.MAX_VALUE, "i16").intValue();
    }

    static int decodeI32(JsonNode wire) {
        return inRange(wire, Integer.MIN_VALUE, Integer.MAX_VALUE, "i32").intValue();
    }

    static long decodeI64(JsonNode wire) {
        return wire.isTextual() ? Long.parseLong(wire.textValue()) : inRange(wire, Long.MIN_VALUE, Long.MAX_VALUE, "i64").longValue();
    }

    static short decodeU08(JsonNode wire) {
        return (short) inRange(wire, 0, unsignedMax(Byte.SIZE), "u08").intValue();
    }

    static int decodeU16(JsonNode wire) {
        return inRange(wire, 0, unsignedMax(Short.SIZE), "u16").intValue();
    }

    static long decodeU32(JsonNode wire) {
        return inRange(wire, 0, unsignedMax(Integer.SIZE), "u32").longValue();
    }

    static long decodeU64(JsonNode wire) {
        if (wire.isTextual()) {
            return Long.parseUnsignedLong(wire.textValue());
        }
        if (wire.isNumber()) {
            // A writer with a signed carrier used to produce `u64` as a signed JSON number, so a negative
            // number down to Long.MIN_VALUE is that legacy form (docs/json-codecs.md, "64-bit integers").
            BigInteger value = wire.bigIntegerValue();
            boolean fits = value.signum() < 0 ? value.bitLength() < Long.SIZE : value.bitLength() <= Long.SIZE;
            if (!fits) {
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
    private static JsonNode inRange(JsonNode wire, long min, long max, String tpe) {
        if (wire.isNumber() && !(wire.canConvertToLong() && wire.longValue() >= min && wire.longValue() <= max)) {
            throw outOfRange(tpe, wire.asText());
        }
        return wire;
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
