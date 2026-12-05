package baboon.runtime.shared

import kotlinx.serialization.json.JsonElement
import kotlinx.serialization.json.JsonPrimitive
import kotlinx.serialization.json.jsonPrimitive
import kotlinx.serialization.json.long

// A JSON integer outside the range of its type is a decoding failure, never another value
// (docs/json-codecs.md, "Integer ranges"). `JsonPrimitive.int` and `.long` cannot enforce that: they
// read a literal beyond 64 bits modulo 2^64 and an exponent form through a double.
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

    private val maxDigits: Int = ULong.MAX_VALUE.toString().length

    // The integer a primitive stands for, as decimal digits with an optional sign. kotlinx reads an
    // integer with an exponent (`1e3`) and JSON whitespace around a literal too; both are kept.
    private fun digits(primitive: JsonPrimitive, tpe: String): String {
        val content = primitive.content.trim(' ', Char(0x09), Char(0x0A), Char(0x0D))
        val exponentAt = content.indexOfFirst { it == 'e' || it == 'E' }
        val mantissa = if (exponentAt < 0) content else content.substring(0, exponentAt)
        val unsigned = mantissa.removePrefix("-")
        if (unsigned.isEmpty() || !unsigned.all { it in '0'..'9' }) throw notAnInteger(tpe, primitive)
        if (exponentAt < 0) return mantissa
        val exponent = content.substring(exponentAt + 1)
        if (exponent.removePrefix("-").removePrefix("+").let { it.isEmpty() || !it.all { c -> c in '0'..'9' } }) throw notAnInteger(tpe, primitive)
        if (unsigned.all { it == '0' }) return "0"
        // An exponent that does not fit an Int moves the value out of every range or makes it a fraction.
        val shift = exponent.toIntOrNull() ?: if (exponent.startsWith("-")) throw notAnInteger(tpe, primitive) else maxDigits
        return when {
            shift >= 0 -> mantissa + "0".repeat(minOf(shift, maxDigits))
            unsigned.length > -shift.toLong() && unsigned.takeLast(-shift).all { it == '0' } -> mantissa.dropLast(-shift)
            else -> throw notAnInteger(tpe, primitive)
        }
    }

    // kotlinx names what is wrong with a literal that is no integer; a literal it accepts none the less is refused here.
    private fun notAnInteger(tpe: String, primitive: JsonPrimitive): BaboonCodecException.DecoderFailure =
        BaboonCodecException.DecoderFailure("$tpe: '${primitive.content}' is not an integer (kotlinx reads ${primitive.long})")

    private fun outOfRange(tpe: String, primitive: JsonPrimitive): BaboonCodecException.DecoderFailure =
        BaboonCodecException.DecoderFailure("$tpe out of range: ${primitive.content}")
}
