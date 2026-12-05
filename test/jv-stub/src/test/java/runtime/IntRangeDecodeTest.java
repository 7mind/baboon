// A JSON integer outside the range of its type is a decode failure, never another value
// (docs/json-codecs.md, "Integer ranges").
//
// Uses the my.ok.intrange fixture (IntValues: a member of every integer type; IntKeys: a map
// keyed by every integer type); generated symbols are produced by mdl :test-gen-regular-adt.
package runtime;

import baboon.runtime.shared.BaboonCodecContext;
import baboon.runtime.shared.BaboonCodecException;
import com.fasterxml.jackson.databind.ObjectMapper;
import my.ok.intrange.IntKeys;
import my.ok.intrange.IntKeys_JsonCodec;
import my.ok.intrange.IntValues;
import my.ok.intrange.IntValues_JsonCodec;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.CsvSource;
import org.junit.jupiter.params.provider.ValueSource;

import java.math.BigInteger;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.function.Function;
import java.util.stream.Collectors;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.junit.jupiter.api.Assertions.fail;

public class IntRangeDecodeTest {

    private final BaboonCodecContext ctx = BaboonCodecContext.Compact;
    private final ObjectMapper om = new ObjectMapper();

    // `read` gives the integer a decoded member stands for: `u64` is carried in a signed long.
    private record Member(String name, BigInteger min, BigInteger max, Function<IntValues, BigInteger> read) {}

    // `read` gives the integers the keys of a decoded map stand for.
    private record Key(String name, BigInteger min, BigInteger max, Function<IntKeys, List<BigInteger>> read) {}

    private static BigInteger unsignedMax(int bits) {
        return BigInteger.ONE.shiftLeft(bits).subtract(BigInteger.ONE);
    }

    private static BigInteger u64(long carrier) {
        return new BigInteger(Long.toUnsignedString(carrier));
    }

    private static List<BigInteger> keysOf(Map<? extends Number, String> map) {
        return map.keySet().stream().map(k -> BigInteger.valueOf(k.longValue())).collect(Collectors.toList());
    }

    private static final Map<String, Member> MEMBERS = new LinkedHashMap<>();
    private static final Map<String, Key> KEYS = new LinkedHashMap<>();

    static {
        MEMBERS.put("i08", new Member("vi08", BigInteger.valueOf(Byte.MIN_VALUE), BigInteger.valueOf(Byte.MAX_VALUE), v -> BigInteger.valueOf(v.vi08())));
        MEMBERS.put("i16", new Member("vi16", BigInteger.valueOf(Short.MIN_VALUE), BigInteger.valueOf(Short.MAX_VALUE), v -> BigInteger.valueOf(v.vi16())));
        MEMBERS.put("i32", new Member("vi32", BigInteger.valueOf(Integer.MIN_VALUE), BigInteger.valueOf(Integer.MAX_VALUE), v -> BigInteger.valueOf(v.vi32())));
        MEMBERS.put("i64", new Member("vi64", BigInteger.valueOf(Long.MIN_VALUE), BigInteger.valueOf(Long.MAX_VALUE), v -> BigInteger.valueOf(v.vi64())));
        MEMBERS.put("u08", new Member("vu08", BigInteger.ZERO, unsignedMax(Byte.SIZE), v -> BigInteger.valueOf(v.vu08())));
        MEMBERS.put("u16", new Member("vu16", BigInteger.ZERO, unsignedMax(Short.SIZE), v -> BigInteger.valueOf(v.vu16())));
        MEMBERS.put("u32", new Member("vu32", BigInteger.ZERO, unsignedMax(Integer.SIZE), v -> BigInteger.valueOf(v.vu32())));
        MEMBERS.put("u64", new Member("vu64", BigInteger.ZERO, unsignedMax(Long.SIZE), v -> u64(v.vu64())));

        KEYS.put("i08", new Key("mi08", BigInteger.valueOf(Byte.MIN_VALUE), BigInteger.valueOf(Byte.MAX_VALUE), v -> keysOf(v.mi08())));
        KEYS.put("i16", new Key("mi16", BigInteger.valueOf(Short.MIN_VALUE), BigInteger.valueOf(Short.MAX_VALUE), v -> keysOf(v.mi16())));
        KEYS.put("i32", new Key("mi32", BigInteger.valueOf(Integer.MIN_VALUE), BigInteger.valueOf(Integer.MAX_VALUE), v -> keysOf(v.mi32())));
        KEYS.put("i64", new Key("mi64", BigInteger.valueOf(Long.MIN_VALUE), BigInteger.valueOf(Long.MAX_VALUE), v -> keysOf(v.mi64())));
        KEYS.put("u08", new Key("mu08", BigInteger.ZERO, unsignedMax(Byte.SIZE), v -> keysOf(v.mu08())));
        KEYS.put("u16", new Key("mu16", BigInteger.ZERO, unsignedMax(Short.SIZE), v -> keysOf(v.mu16())));
        KEYS.put("u32", new Key("mu32", BigInteger.ZERO, unsignedMax(Integer.SIZE), v -> keysOf(v.mu32())));
        KEYS.put("u64", new Key("mu64", BigInteger.ZERO, unsignedMax(Long.SIZE),
            v -> v.mu64().keySet().stream().map(IntRangeDecodeTest::u64).collect(Collectors.toList())));
    }

    // The 64-bit types travel as decimal strings; the decoders read the JSON-number form as well.
    private static List<String> wireForms(String tpe, BigInteger value) {
        if (tpe.equals("i64") || tpe.equals("u64")) {
            return List.of("\"" + value + "\"", value.toString());
        }
        return List.of(value.toString());
    }

    // A negative JSON number down to Long.MIN_VALUE is the legacy signed form of `u64` (see below),
    // so beneath the least value of `u64` the number form is refused only from there on.
    private static List<String> belowTheLeast(String tpe) {
        if (tpe.equals("u64")) {
            return List.of("\"-1\"", BigInteger.valueOf(Long.MIN_VALUE).subtract(BigInteger.ONE).toString());
        }
        return wireForms(tpe, MEMBERS.get(tpe).min().subtract(BigInteger.ONE));
    }

    private IntValues decodeValues(String tpe, String literal) throws Exception {
        var fields = MEMBERS.values().stream()
            .map(m -> "\"" + m.name() + "\":" + (m.name().equals(MEMBERS.get(tpe).name()) ? literal : "0"))
            .collect(Collectors.joining(",", "{", "}"));
        return IntValues_JsonCodec.INSTANCE.decode(ctx, om.readTree(fields));
    }

    private IntKeys decodeKeys(String tpe, BigInteger key) throws Exception {
        var fields = KEYS.values().stream()
            .map(k -> "\"" + k.name() + "\":" + (k.name().equals(KEYS.get(tpe).name()) ? "{\"" + key + "\":\"v\"}" : "{}"))
            .collect(Collectors.joining(",", "{", "}"));
        return IntKeys_JsonCodec.INSTANCE.decode(ctx, om.readTree(fields));
    }

    // null when the literal is refused; otherwise what it was decoded as.
    private String accepted(String tpe, String literal) throws Exception {
        IntValues decoded;
        try {
            decoded = decodeValues(tpe, literal);
        } catch (RuntimeException refusal) {
            return null;
        }
        return tpe + ": " + literal + " decoded as " + MEMBERS.get(tpe).read().apply(decoded);
    }

    private void assertRefused(String tpe, List<String> literals) throws Exception {
        var failures = new ArrayList<String>();
        for (var literal : literals) {
            var accepted = accepted(tpe, literal);
            if (accepted != null) {
                failures.add(accepted);
            }
        }
        assertEquals(List.of(), failures);
    }

    private void assertKeyRefused(String tpe, BigInteger key) throws Exception {
        IntKeys decoded;
        try {
            decoded = decodeKeys(tpe, key);
        } catch (RuntimeException refusal) {
            return;
        }
        fail(tpe + ": key " + key + " decoded as " + KEYS.get(tpe).read().apply(decoded));
    }

    @ParameterizedTest
    @ValueSource(strings = {"i08", "i16", "i32", "i64", "u08", "u16", "u32", "u64"})
    void theLeastAndTheGreatestValueDecode(String tpe) throws Exception {
        var m = MEMBERS.get(tpe);
        for (var value : List.of(m.min(), m.max())) {
            assertEquals(value, m.read().apply(decodeValues(tpe, wireForms(tpe, value).get(0))), tpe + ": " + value);
        }
    }

    @ParameterizedTest
    @ValueSource(strings = {"i08", "i16", "i32", "i64", "u08", "u16", "u32", "u64"})
    void theValueBelowTheLeastIsRefused(String tpe) throws Exception {
        assertRefused(tpe, belowTheLeast(tpe));
    }

    @ParameterizedTest
    @ValueSource(strings = {"i08", "i16", "i32", "i64", "u08", "u16", "u32", "u64"})
    void theValueAboveTheGreatestIsRefused(String tpe) throws Exception {
        assertRefused(tpe, wireForms(tpe, MEMBERS.get(tpe).max().add(BigInteger.ONE)));
    }

    // 2^32 + 1, 2^8 + 1, 2^16 + 1 and 2^64 + 1 wrap to 1 when narrowed; -1 wraps to the greatest
    // value of an unsigned type.
    @ParameterizedTest
    @CsvSource({
        "i32, 4294967297",
        "i32, 18446744073709551617",
        "i08, 257",
        "i16, 65537",
        "i64, 18446744073709551617",
        "i64, '\"18446744073709551617\"'",
        "u08, 257",
        "u16, 65537",
        "u32, 4294967297",
        "u64, 18446744073709551617",
        "u64, '\"18446744073709551617\"'",
        "u08, -1",
        "u16, -1",
        "u32, -1",
        "u64, '\"-1\"'",
    })
    void aValueThatNarrowingWouldBringIntoTheRangeIsRefused(String tpe, String literal) throws Exception {
        assertRefused(tpe, List.of(literal));
    }

    @ParameterizedTest
    @ValueSource(strings = {"i08", "i16", "i32", "i64", "u08", "u16", "u32", "u64"})
    void aNumberOutOfRangeIsADecoderFailureThatNamesTheType(String tpe) {
        var literal = MEMBERS.get(tpe).max().add(BigInteger.ONE).toString();
        var failure = assertThrows(BaboonCodecException.DecoderFailure.class, () -> decodeValues(tpe, literal));
        assertTrue(failure.getMessage().contains(tpe + " out of range"), failure.getMessage());
    }

    // A writer with a signed carrier used to produce `u64` as a signed JSON number; documents written
    // that way keep decoding (docs/json-codecs.md, "64-bit integers").
    @Test
    void aNegativeNumberIsTheLegacySignedFormOfU64() throws Exception {
        var m = MEMBERS.get("u64");
        assertEquals(m.max(), m.read().apply(decodeValues("u64", "-1")));
        assertEquals(BigInteger.ONE.shiftLeft(Long.SIZE - 1), m.read().apply(decodeValues("u64", Long.toString(Long.MIN_VALUE))));
    }

    // The JSON-number form of a 64-bit value, which older writers produced, decodes exactly.
    @ParameterizedTest
    @CsvSource({
        "i64, -9223372036854775808",
        "i64, 9223372036854775807",
        "i64, 9007199254740993",
        "u64, 9007199254740993",
        "u64, 9223372036854775807",
        "u64, 9223372036854775808",
        "u64, 18446744073709551615",
    })
    void theNumberFormOfA64BitValueDecodesExactly(String tpe, String literal) throws Exception {
        assertEquals(new BigInteger(literal), MEMBERS.get(tpe).read().apply(decodeValues(tpe, literal)));
    }

    // Jackson holds a number written with a fraction or an exponent as a double. Strictly between
    // -2^63 and 2^63 the value that counts is the one the double holds, exactly; its shortest
    // decimal spelling is another number.
    @ParameterizedTest
    @CsvSource({
        "u64, 4611686018427387904.0, 4611686018427387904",
        "u64, 9223372036854774784.0, 9223372036854774784",
        "i64, 4611686018427387904.0, 4611686018427387904",
        "i64, -9223372036854774784.0, -9223372036854774784",
        "u08, 255.0, 255",
    })
    void aNumberHeldAsADoubleDecodesToTheValueItHolds(String tpe, String literal, String expected) throws Exception {
        assertEquals(new BigInteger(expected), MEMBERS.get(tpe).read().apply(decodeValues(tpe, literal)), tpe + ": " + literal);
    }

    @ParameterizedTest
    @ValueSource(strings = {"i08", "i16", "i32", "i64", "u08", "u16", "u32", "u64"})
    void aSmallNumberWithAFractionOfZeroDecodes(String tpe) throws Exception {
        assertEquals(BigInteger.ONE, MEMBERS.get(tpe).read().apply(decodeValues(tpe, "1.0")));
    }

    // The double 2^63 is what Jackson makes of 9223372036854775807.0 and of 9223372036854775808.0
    // alike, and -2^63 of -9223372036854775808.0 and of -9223372036854775809.0: at or beyond 2^63
    // in magnitude a double no longer tells a literal inside a 64-bit type from its neighbour
    // outside, so it is refused for both types (docs/json-codecs.md, "64-bit integers"). The
    // integer spelling of the same values is exact and decodes (the cases above).
    @ParameterizedTest
    @ValueSource(strings = {"i64", "u64"})
    void aDoubleAtOrBeyondTwoToThe63rdIsRefused(String tpe) throws Exception {
        assertRefused(tpe, List.of("-9223372036854775808.0", "-9223372036854775809.0", "9223372036854775807.0", "9223372036854775808.0", "1e19"));
    }

    // A negative number inside that bound is the legacy signed form of `u64` with a fraction too.
    @Test
    void aNegativeDoubleIsTheLegacySignedFormOfU64() throws Exception {
        var m = MEMBERS.get("u64");
        assertEquals(m.max(), m.read().apply(decodeValues("u64", "-1.0")));
        assertEquals(BigInteger.ONE.shiftLeft(Long.SIZE - 1).add(BigInteger.valueOf(1024)), m.read().apply(decodeValues("u64", "-9223372036854774784.0")));
    }

    @Test
    void aNumberHeldAsADoubleOutsideTheRangeIsRefused() throws Exception {
        assertRefused("i64", List.of("-9223372036854777856.0", "1e19"));
        assertRefused("u64", List.of("18446744073709551616.0", "18446744073709551615.0", "-9223372036854777856.0", "1e20"));
        assertRefused("i32", List.of("2147483648.0", "1e10"));
        assertRefused("u08", List.of("256.0", "-1.0"));
    }

    @ParameterizedTest
    @CsvSource({
        "i32, 1.9, 1",
        "i32, -1.9, -1",
        "i08, -128.9, -128",
        "u08, 255.9, 255",
        "u64, 1.9, 1",
        "u64, -0.9, 0",
        "i64, -0.9, 0",
    })
    void aFractionInsideTheRangeIsDroppedAsBefore(String tpe, String literal, String expected) throws Exception {
        assertEquals(new BigInteger(expected), MEMBERS.get(tpe).read().apply(decodeValues(tpe, literal)), tpe + ": " + literal);
    }

    @ParameterizedTest
    @ValueSource(strings = {"i08", "i16", "i32", "i64", "u08", "u16", "u32", "u64"})
    void theLeastAndTheGreatestMapKeyDecode(String tpe) throws Exception {
        var k = KEYS.get(tpe);
        for (var key : List.of(k.min(), k.max())) {
            assertEquals(List.of(key), k.read().apply(decodeKeys(tpe, key)), tpe + ": key " + key);
        }
    }

    @ParameterizedTest
    @ValueSource(strings = {"i08", "i16", "i32", "i64", "u08", "u16", "u32", "u64"})
    void theMapKeyBelowTheLeastIsRefused(String tpe) throws Exception {
        assertKeyRefused(tpe, KEYS.get(tpe).min().subtract(BigInteger.ONE));
    }

    @ParameterizedTest
    @ValueSource(strings = {"i08", "i16", "i32", "i64", "u08", "u16", "u32", "u64"})
    void theMapKeyAboveTheGreatestIsRefused(String tpe) throws Exception {
        assertKeyRefused(tpe, KEYS.get(tpe).max().add(BigInteger.ONE));
    }

    // 2^64 + 1 wraps to 1 when narrowed.
    @ParameterizedTest
    @ValueSource(strings = {"i08", "i16", "i32", "i64", "u08", "u16", "u32", "u64"})
    void aMapKeyThatNarrowingWouldBringIntoTheRangeIsRefused(String tpe) throws Exception {
        assertKeyRefused(tpe, BigInteger.ONE.shiftLeft(Long.SIZE).add(BigInteger.ONE));
    }

    // The carriers of these three types hold values beyond their ranges, so the runtime checks the
    // key itself and names the type; the other keys are refused by the parser of their carrier.
    @ParameterizedTest
    @ValueSource(strings = {"u08", "u16", "u32"})
    void aNarrowUnsignedMapKeyOutOfRangeIsADecoderFailureThatNamesTheType(String tpe) {
        for (var key : List.of(BigInteger.ONE.negate(), KEYS.get(tpe).max().add(BigInteger.ONE))) {
            var failure = assertThrows(BaboonCodecException.DecoderFailure.class, () -> decodeKeys(tpe, key));
            assertTrue(failure.getMessage().contains(tpe + " out of range"), failure.getMessage());
        }
    }
}
