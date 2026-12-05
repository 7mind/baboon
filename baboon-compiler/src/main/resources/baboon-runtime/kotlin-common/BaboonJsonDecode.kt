package baboon.runtime.shared

import kotlinx.serialization.json.JsonElement
import kotlinx.serialization.json.JsonPrimitive
import kotlinx.serialization.json.jsonPrimitive
import kotlinx.serialization.json.long

// A JSON integer outside the range of its type is a decoding failure, never another value
// (docs/json-codecs.md, "Integer ranges"). What spells an integer is decided as it was when the
// decoders were `JsonPrimitive.int` and `.long`: by kotlinx. Those two cannot hold a value to its
// range, though: they read a literal beyond 64 bits modulo 2^64 and an exponent form through a double.
object BaboonJsonDecode {
    fun i08(wire: JsonElement): Byte = signed(wire, Byte.MIN_VALUE.toLong(), Byte.MAX_VALUE.toLong(), "i08").toByte()
    fun i16(wire: JsonElement): Short = signed(wire, Short.MIN_VALUE.toLong(), Short.MAX_VALUE.toLong(), "i16").toShort()
    fun i32(wire: JsonElement): Int = signed(wire, Int.MIN_VALUE.toLong(), Int.MAX_VALUE.toLong(), "i32").toInt()
    fun i64(wire: JsonElement): Long = signed(wire, Long.MIN_VALUE, Long.MAX_VALUE, "i64")
    fun u08(wire: JsonElement): UByte = signed(wire, UByte.MIN_VALUE.toLong(), UByte.MAX_VALUE.toLong(), "u08").toUByte()
    fun u16(wire: JsonElement): UShort = signed(wire, UShort.MIN_VALUE.toLong(), UShort.MAX_VALUE.toLong(), "u16").toUShort()
    fun u32(wire: JsonElement): UInt = signed(wire, UInt.MIN_VALUE.toLong(), UInt.MAX_VALUE.toLong(), "u32").toUInt()

    fun u64(wire: JsonElement): ULong {
        val primitive = wire.jsonPrimitive
        // The canonical form is the unsigned decimal string, in every spelling `toULongOrNull` reads.
        primitive.content.toULongOrNull()?.let { return it }
        val digits = digits(primitive, "u64")
        // A writer with a signed carrier used to produce `u64` as a signed JSON number, so a negative
        // number down to Long.MIN_VALUE is that legacy form (docs/json-codecs.md, "64-bit integers");
        // the string form never carried a negative value.
        val legacy = if (primitive.isString) null else digits.toLongOrNull()?.toULong()
        return digits.toULongOrNull() ?: legacy ?: throw outOfRange("u64", primitive)
    }

    private fun signed(wire: JsonElement, min: Long, max: Long, tpe: String): Long {
        val primitive = wire.jsonPrimitive
        val value = digits(primitive, tpe).toLongOrNull()
        if (value == null || value < min || value > max) throw outOfRange(tpe, primitive)
        return value
    }

    // 10^18 < 2^63: kotlinx reads a literal of this many digits, without an exponent, exactly.
    private const val exactDigits: Int = 18

    private val maxDigits: Int = ULong.MAX_VALUE.toString().length

    // The integer a primitive stands for, as decimal digits with an optional minus.
    private fun digits(primitive: JsonPrimitive, tpe: String): String {
        val content = primitive.content
        val written = written(content)
        val read = try {
            primitive.long
        } catch (e: NumberFormatException) {
            // kotlinx cannot hold an integer beyond 64 bits; whether that one is out of range is for
            // its type to say. Whatever else kotlinx refuses stays refused, with the failure it names.
            if (written != null && written.toLongOrNull() == null) return written
            throw e
        }
        if (content.none { it == 'e' || it == 'E' } && content.count { it in '0'..'9' } <= exactDigits) return read.toString()
        return written ?: throw BaboonCodecException.DecoderFailure("$tpe: '$content' is not an integer (kotlinx reads $read)")
    }

    // The digits of a literal in the spellings kotlinx reads: JSON whitespace around it, quotes around
    // it, a minus, digits, and an exponent, in which a sign may stand anywhere and the last one counts.
    // Null for anything else, and for a literal that is a fraction.
    private fun written(content: String): String? {
        val trimmed = content.trim(' ', Char(0x09), Char(0x0A), Char(0x0D))
        val quoted = trimmed.length >= 2 && trimmed.first() == '"' && trimmed.last() == '"'
        val literal = if (quoted) trimmed.substring(1, trimmed.length - 1) else trimmed
        val negative = literal.startsWith('-')
        val unsigned = if (negative) literal.substring(1) else literal
        val exponentAt = unsigned.indexOfFirst { it == 'e' || it == 'E' }
        val mantissa = if (exponentAt < 0) unsigned else unsigned.substring(0, exponentAt)
        val exponent = if (exponentAt < 0) "" else unsigned.substring(exponentAt + 1)
        if (!mantissa.all { it in '0'..'9' } || !exponent.all { it in '0'..'9' || it == '+' || it == '-' }) return null
        // kotlinx takes an exponent without digits before it only after a minus, and reads zero.
        if (mantissa.isEmpty() && !(negative && exponentAt == 0)) return null
        val significant = mantissa.trimStart('0')
        if (significant.isEmpty()) return "0"
        val sign = if (negative) "-" else ""
        val power = exponent.filter { it in '0'..'9' }.trimStart('0')
        if (power.isEmpty()) return sign + significant
        val up = exponent.lastOrNull { it == '+' || it == '-' } != '-'
        // A power that does not fit an Int moves the value out of every range or makes it a fraction.
        val shift = power.toIntOrNull() ?: if (up) maxDigits else return null
        return when {
            up -> sign + significant + "0".repeat(minOf(shift, maxDigits))
            significant.length > shift && significant.takeLast(shift).all { it == '0' } -> sign + significant.dropLast(shift)
            else -> null
        }
    }

    private fun outOfRange(tpe: String, primitive: JsonPrimitive): BaboonCodecException.DecoderFailure =
        BaboonCodecException.DecoderFailure("$tpe out of range: ${primitive.content}")
}
