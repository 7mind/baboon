// A JSON integer outside the range of its type is a decode failure, never another value
// (docs/json-codecs.md, "Integer ranges").
//
// Uses the my.ok.intrange fixture (IntValues: a member of every integer type; IntKeys: a map
// keyed by every integer type); generated symbols are produced by mdl :test-gen-regular-adt.
package runtime

import baboon.runtime.shared.BaboonCodecContext
import baboon.runtime.shared.BaboonCodecException
import baboon.runtime.shared.BaboonJsonDecode
import kotlinx.serialization.json.Json
import kotlinx.serialization.json.JsonElement
import kotlinx.serialization.json.JsonPrimitive
import kotlinx.serialization.json.int
import kotlinx.serialization.json.jsonArray
import kotlinx.serialization.json.jsonPrimitive
import kotlinx.serialization.json.long
import my.ok.intrange.IntKeys
import my.ok.intrange.IntKeys_JsonCodec
import my.ok.intrange.IntValues
import my.ok.intrange.IntValues_JsonCodec
import org.junit.jupiter.api.Assertions.assertEquals
import org.junit.jupiter.api.Assertions.assertThrows
import org.junit.jupiter.api.Assertions.assertTrue
import org.junit.jupiter.api.Test
import org.junit.jupiter.params.ParameterizedTest
import org.junit.jupiter.params.provider.CsvSource
import org.junit.jupiter.params.provider.ValueSource
import java.math.BigInteger
import kotlin.test.fail

class IntRangeDecodeTest {

    private val ctx = BaboonCodecContext.Compact

    private class Member(val name: String, val min: BigInteger, val max: BigInteger, val read: (IntValues) -> BigInteger)

    private class Key(val name: String, val min: BigInteger, val max: BigInteger, val read: (IntKeys) -> List<BigInteger>)

    private fun big(n: Any): BigInteger = BigInteger(n.toString())

    private val members = linkedMapOf(
        "i08" to Member("vi08", big(Byte.MIN_VALUE), big(Byte.MAX_VALUE)) { big(it.vi08) },
        "i16" to Member("vi16", big(Short.MIN_VALUE), big(Short.MAX_VALUE)) { big(it.vi16) },
        "i32" to Member("vi32", big(Int.MIN_VALUE), big(Int.MAX_VALUE)) { big(it.vi32) },
        "i64" to Member("vi64", big(Long.MIN_VALUE), big(Long.MAX_VALUE)) { big(it.vi64) },
        "u08" to Member("vu08", big(UByte.MIN_VALUE), big(UByte.MAX_VALUE)) { big(it.vu08) },
        "u16" to Member("vu16", big(UShort.MIN_VALUE), big(UShort.MAX_VALUE)) { big(it.vu16) },
        "u32" to Member("vu32", big(UInt.MIN_VALUE), big(UInt.MAX_VALUE)) { big(it.vu32) },
        "u64" to Member("vu64", big(ULong.MIN_VALUE), big(ULong.MAX_VALUE)) { big(it.vu64) },
    )

    private val keys = linkedMapOf(
        "i08" to Key("mi08", big(Byte.MIN_VALUE), big(Byte.MAX_VALUE)) { it.mi08.keys.map(::big) },
        "i16" to Key("mi16", big(Short.MIN_VALUE), big(Short.MAX_VALUE)) { it.mi16.keys.map(::big) },
        "i32" to Key("mi32", big(Int.MIN_VALUE), big(Int.MAX_VALUE)) { it.mi32.keys.map(::big) },
        "i64" to Key("mi64", big(Long.MIN_VALUE), big(Long.MAX_VALUE)) { it.mi64.keys.map(::big) },
        "u08" to Key("mu08", big(UByte.MIN_VALUE), big(UByte.MAX_VALUE)) { it.mu08.keys.map(::big) },
        "u16" to Key("mu16", big(UShort.MIN_VALUE), big(UShort.MAX_VALUE)) { it.mu16.keys.map(::big) },
        "u32" to Key("mu32", big(UInt.MIN_VALUE), big(UInt.MAX_VALUE)) { it.mu32.keys.map(::big) },
        "u64" to Key("mu64", big(ULong.MIN_VALUE), big(ULong.MAX_VALUE)) { it.mu64.keys.map(::big) },
    )

    // The 64-bit types travel as decimal strings; the decoders read the JSON-number form as well.
    private fun wireForms(tpe: String, value: BigInteger): List<String> =
        if (tpe == "i64" || tpe == "u64") listOf("\"$value\"", value.toString()) else listOf(value.toString())

    // A negative JSON number down to Long.MIN_VALUE is the legacy signed form of `u64`
    // (LegacyInt64WireTest), so beneath the least value of `u64` the number form is refused only
    // from there on.
    private fun belowTheLeast(tpe: String): List<String> =
        if (tpe == "u64") listOf("\"-1\"", (big(Long.MIN_VALUE) - BigInteger.ONE).toString())
        else wireForms(tpe, members.getValue(tpe).min - BigInteger.ONE)

    private fun decodeValues(tpe: String, literal: String): IntValues {
        val fields = members.values.joinToString(",", "{", "}") { "\"${it.name}\":${if (it.name == members.getValue(tpe).name) literal else "0"}" }
        return IntValues_JsonCodec.decode(ctx, Json.parseToJsonElement(fields))
    }

    private fun decodeValue(tpe: String, literal: String): BigInteger = members.getValue(tpe).read(decodeValues(tpe, literal))

    private fun decodeKeys(tpe: String, key: BigInteger): IntKeys {
        val fields = keys.values.joinToString(",", "{", "}") { "\"${it.name}\":${if (it.name == keys.getValue(tpe).name) "{\"$key\":\"v\"}" else "{}"}" }
        return IntKeys_JsonCodec.decode(ctx, Json.parseToJsonElement(fields))
    }

    // null when the literal is refused; otherwise what it was decoded as.
    private fun accepted(tpe: String, literal: String): String? {
        val decoded = try {
            decodeValue(tpe, literal)
        } catch (refusal: Exception) {
            return null
        }
        return "$tpe: $literal decoded as $decoded"
    }

    private fun assertRefused(tpe: String, literals: List<String>) {
        assertEquals(emptyList<String>(), literals.mapNotNull { accepted(tpe, it) })
    }

    private fun assertKeyRefused(tpe: String, key: BigInteger) {
        val decoded = try {
            decodeKeys(tpe, key)
        } catch (refusal: Exception) {
            return
        }
        fail("$tpe: key $key decoded as ${keys.getValue(tpe).read(decoded)}")
    }

    @ParameterizedTest
    @ValueSource(strings = ["i08", "i16", "i32", "i64", "u08", "u16", "u32", "u64"])
    fun theLeastAndTheGreatestValueDecode(tpe: String) {
        val m = members.getValue(tpe)
        for (value in listOf(m.min, m.max)) {
            assertEquals(value, decodeValue(tpe, wireForms(tpe, value).first()), "$tpe: $value")
        }
    }

    @ParameterizedTest
    @ValueSource(strings = ["i08", "i16", "i32", "i64", "u08", "u16", "u32", "u64"])
    fun theValueBelowTheLeastIsRefused(tpe: String) {
        assertRefused(tpe, belowTheLeast(tpe))
    }

    @ParameterizedTest
    @ValueSource(strings = ["i08", "i16", "i32", "i64", "u08", "u16", "u32", "u64"])
    fun theValueAboveTheGreatestIsRefused(tpe: String) {
        assertRefused(tpe, wireForms(tpe, members.getValue(tpe).max + BigInteger.ONE))
    }

    // 2^32 + 1, 2^8 + 1, 2^16 + 1 and 2^64 + 1 wrap to 1 when narrowed; -1 wraps to the greatest
    // value of an unsigned type.
    @ParameterizedTest
    @CsvSource(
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
    )
    fun aValueThatNarrowingWouldBringIntoTheRangeIsRefused(tpe: String, literal: String) {
        assertRefused(tpe, listOf(literal))
    }

    @ParameterizedTest
    @ValueSource(strings = ["i08", "i16", "i32", "i64", "u08", "u16", "u32", "u64"])
    fun aNumberOutOfRangeIsADecoderFailureThatNamesTheType(tpe: String) {
        val literal = (members.getValue(tpe).max + BigInteger.ONE).toString()
        val failure = assertThrows(BaboonCodecException.DecoderFailure::class.java) { decodeValues(tpe, literal) }
        assertTrue(failure.message.contains("$tpe out of range"), failure.message)
    }

    // The JSON-number form of a 64-bit value, which older writers produced, decodes exactly.
    @ParameterizedTest
    @CsvSource(
        "i64, -9223372036854775808",
        "i64, 9223372036854775807",
        "i64, 9007199254740993",
        "u64, 9007199254740993",
        "u64, 18446744073709551615",
        "u64, -9223372036854775808",
    )
    fun theNumberFormOfA64BitValueDecodesExactly(tpe: String, literal: String) {
        val expected = if (tpe == "u64") big(BigInteger(literal).toLong().toULong()) else BigInteger(literal)
        assertEquals(expected, decodeValue(tpe, literal))
    }

    // kotlinx reads an integer written with an exponent; that form keeps decoding, exactly and
    // within the range of the type.
    @Test
    fun anIntegerWithAnExponentDecodesExactlyOrIsRefused() {
        assertEquals(big(100), decodeValue("i32", "1e2"))
        assertEquals(big(100), decodeValue("u08", "1E+2"))
        assertEquals(big(-1), decodeValue("i08", "-10e-1"))
        assertEquals(big(0), decodeValue("i16", "0e5"))
        assertEquals(big("1000000000000000000"), decodeValue("i64", "1e18"))
        assertEquals(big("1234567890123456780"), decodeValue("i64", "123456789012345678e1"))
        assertEquals(big("10000000000000000000"), decodeValue("u64", "1e19"))
        assertRefused("i32", listOf("1e10", "18446744073709551617e0", "15e-1", "1e99999999999"))
        assertRefused("i64", listOf("1e19", "18446744073709551617e0"))
        assertRefused("u08", listOf("256e0", "-1e0"))
        assertRefused("u64", listOf("1e20"))
    }

    // The decoders were `jsonPrimitive.int` and `.long`, and for `u64` `content.toULongOrNull()` before
    // `.long`. Whatever those read for a value inside the range is still read: a string where a number
    // is expected, JSON whitespace or quotes around the literal, the exponent forms kotlinx takes, and
    // for `u64` a leading plus and the decimal digits of any script.
    @ParameterizedTest
    @CsvSource(
        "i08, '\"-128\"', -128",
        "i32, '\"2147483647\"', 2147483647",
        "u08, '\"255\"', 255",
        "u32, '\" 7 \"', 7",
        "i16, '\"007\"', 7",
        "i64, '\"\\\"-5\\\"\"', -5",
        "u16, '\" \\\"65535\\\" \"', 65535",
        "i32, 1e, 1",
        "i32, 1E+, 1",
        "i32, 1e-+1, 10",
        "i08, -e, 0",
        "u64, '\"+1\"', 1",
        "u64, +1, 1",
        "u64, '\"+18446744073709551615\"', 18446744073709551615",
        "u64, '\"00018446744073709551615\"', 18446744073709551615",
        "u64, '\"\u0664\u0662\"', 42",
        "u64, '\"-0\"', 0",
        "u64, '\" 5 \"', 5",
        "u64, '\"1e2\"', 100",
    )
    fun aSpellingTheEarlierDecodersReadStillDecodes(tpe: String, literal: String, expected: String) {
        assertEquals(BigInteger(expected), decodeValue(tpe, literal), "$tpe: $literal")
    }

    // The legacy signed form of `u64` is a number; a negative value in a string is refused in every spelling.
    @Test
    fun aNegativeStringIsRefusedForAnUnsignedTypeInEverySpelling() {
        assertRefused("u64", listOf("\"-1\"", "\" -1 \"", "\"-1e0\"", "\"\\\"-1\\\"\""))
        assertRefused("u08", listOf("\"-1\"", "\" -1 \"", "\"-1e0\""))
    }

    private class Earlier(val tpe: String, val now: (JsonElement) -> Any, val before: (JsonElement) -> Any)

    // `before` is the decoder of each type as it was, without the narrowing that followed it.
    private val earlier = listOf(
        Earlier("i08", BaboonJsonDecode::i08) { it.jsonPrimitive.int },
        Earlier("i16", BaboonJsonDecode::i16) { it.jsonPrimitive.int },
        Earlier("i32", BaboonJsonDecode::i32) { it.jsonPrimitive.int },
        Earlier("i64", BaboonJsonDecode::i64) { it.jsonPrimitive.long },
        Earlier("u08", BaboonJsonDecode::u08) { it.jsonPrimitive.int },
        Earlier("u16", BaboonJsonDecode::u16) { it.jsonPrimitive.int },
        Earlier("u32", BaboonJsonDecode::u32) { it.jsonPrimitive.long },
        Earlier("u64", BaboonJsonDecode::u64) { it.jsonPrimitive.content.toULongOrNull() ?: it.jsonPrimitive.long },
    )

    // Every string of up to four of these characters, as a JSON string and, where kotlinx parses it
    // as one, as an unquoted literal: the decoder reads what the earlier one read, unless the value
    // is outside the range or a negative one stands in a string for `u64`. Strings this short
    // cannot reach the two losses of kotlinx (a literal beyond 64 bits, an exponent form through a
    // double), so the earlier value is the value written. One thing is read that was not: `.long`
    // could not hold an exponent form of a `u64` above the signed range (`1e19`).
    @Test
    fun everyShortSpellingDecodesAsTheEarlierDecodersReadIt() {
        val alphabet = listOf('0', '1', '9', '-', '+', 'e', 'E', '.', ' ', '"', '\u0663')
        val spellings = generateSequence(listOf("")) { layer -> layer.flatMap { prefix -> alphabet.map { prefix + it } } }.drop(1).take(4).flatten()
        val differences = mutableListOf<String>()
        for (spelling in spellings) {
            val literal = spelling.takeIf { ' ' !in it && '"' !in it }
                ?.let { runCatching { Json.parseToJsonElement("[$it]").jsonArray[0] }.getOrNull() }
                ?.takeIf { it is JsonPrimitive && !it.isString }
            for (wire in listOfNotNull(JsonPrimitive(spelling), literal)) {
                for (e in earlier) {
                    val m = members.getValue(e.tpe)
                    val before = runCatching { big(e.before(wire)) }.getOrNull()?.let {
                        when {
                            it >= m.min && it <= m.max -> it
                            // the legacy signed form of `u64`
                            e.tpe == "u64" && !wire.jsonPrimitive.isString -> big(it.toLong().toULong())
                            else -> null
                        }
                    }
                    val now = runCatching { big(e.now(wire)) }.getOrNull()
                    val beyondTheSignedRange = e.tpe == "u64" && before == null && now != null && now > big(Long.MAX_VALUE)
                    if (before != now && !beyondTheSignedRange) differences += "${e.tpe}: $wire was $before, is $now"
                }
            }
        }
        assertEquals(emptyList<String>(), differences.take(20), "${differences.size} differences")
    }

    @ParameterizedTest
    @ValueSource(strings = ["i08", "i16", "i32", "i64", "u08", "u16", "u32", "u64"])
    fun theLeastAndTheGreatestMapKeyDecode(tpe: String) {
        val k = keys.getValue(tpe)
        for (key in listOf(k.min, k.max)) {
            assertEquals(listOf(key), k.read(decodeKeys(tpe, key)), "$tpe: key $key")
        }
    }

    @ParameterizedTest
    @ValueSource(strings = ["i08", "i16", "i32", "i64", "u08", "u16", "u32", "u64"])
    fun theMapKeyBelowTheLeastIsRefused(tpe: String) {
        assertKeyRefused(tpe, keys.getValue(tpe).min - BigInteger.ONE)
    }

    @ParameterizedTest
    @ValueSource(strings = ["i08", "i16", "i32", "i64", "u08", "u16", "u32", "u64"])
    fun theMapKeyAboveTheGreatestIsRefused(tpe: String) {
        assertKeyRefused(tpe, keys.getValue(tpe).max + BigInteger.ONE)
    }
}
