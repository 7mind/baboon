// A JSON integer outside the range of its type is a decode failure, never another value
// (docs/json-codecs.md, "Integer ranges"). The value decoders used to read a 64-bit integer and
// narrow it, so `4294967297` for an `i32` member decoded as `1`.
//
// Uses the my.ok.intrange fixture (IntValues: a member of every integer type; IntKeys: maps keyed
// by integers); generated symbols are produced by mdl :test-gen-regular-adt.
package runtime

import baboon.runtime.shared.BaboonCodecContext
import io.circe.parser.parse
import io.circe.{DecodingFailure, Json}
import my.ok.intrange.{IntKeys, IntKeys_JsonCodec, IntValues, IntValues_JsonCodec}
import org.scalatest.Assertion
import org.scalatest.funsuite.AnyFunSuite

object IntRangeDecodeSpec {
  // `read` gives the integer a decoded member stands for: the unsigned types are carried in the
  // signed JVM type of the same width.
  private final case class Member(name: String, tpe: String, min: BigInt, max: BigInt, read: IntValues => BigInt)

  // `read` gives the integers the keys of a decoded map stand for.
  private final case class Key(name: String, tpe: String, min: BigInt, max: BigInt, read: IntKeys => Set[BigInt])
}

class IntRangeDecodeSpec extends AnyFunSuite {
  import IntRangeDecodeSpec.*

  private val ctx = BaboonCodecContext.Compact

  private def json(s: String): Json = parse(s).getOrElse(fail(s"test setup: invalid JSON literal: $s"))

  private def unsignedMax(bits: Int): BigInt = (BigInt(1) << bits) - 1

  private val members: List[Member] = List(
    Member("vi08", "i08", BigInt(Byte.MinValue.toInt), BigInt(Byte.MaxValue.toInt), v => BigInt(v.vi08.toInt)),
    Member("vi16", "i16", BigInt(Short.MinValue.toInt), BigInt(Short.MaxValue.toInt), v => BigInt(v.vi16.toInt)),
    Member("vi32", "i32", BigInt(Int.MinValue), BigInt(Int.MaxValue), v => BigInt(v.vi32)),
    Member("vi64", "i64", BigInt(Long.MinValue), BigInt(Long.MaxValue), v => BigInt(v.vi64)),
    Member("vu08", "u08", BigInt(0), unsignedMax(java.lang.Byte.SIZE), v => BigInt(java.lang.Byte.toUnsignedInt(v.vu08))),
    Member("vu16", "u16", BigInt(0), unsignedMax(java.lang.Short.SIZE), v => BigInt(java.lang.Short.toUnsignedInt(v.vu16))),
    Member("vu32", "u32", BigInt(0), unsignedMax(java.lang.Integer.SIZE), v => BigInt(java.lang.Integer.toUnsignedLong(v.vu32))),
    Member("vu64", "u64", BigInt(0), unsignedMax(java.lang.Long.SIZE), v => BigInt(java.lang.Long.toUnsignedString(v.vu64))),
  )

  private def member(tpe: String): Member = members.find(_.tpe == tpe).getOrElse(fail(s"test setup: no member of type $tpe"))

  // The 64-bit types travel as decimal strings; the decoders read the JSON-number form as well.
  private def wireForms(m: Member, value: BigInt): List[String] =
    if (m.tpe == "i64" || m.tpe == "u64") List(s""""$value"""", value.toString) else List(value.toString)

  // A negative JSON number down to Long.MinValue is the legacy signed form of `u64` (see below),
  // so beneath the least value of `u64` the number form is refused only from there on.
  private def belowTheLeast(m: Member): List[String] =
    if (m.tpe == "u64") List(s""""${m.min - 1}"""", (BigInt(Long.MinValue) - 1).toString) else wireForms(m, m.min - 1)

  private def decodeValues(m: Member, literal: String): Either[Throwable, IntValues] = {
    val fields = members.map(other => s""""${other.name}":${if (other.name == m.name) literal else "0"}""")
    IntValues_JsonCodec.instance.decode(ctx, json(fields.mkString("{", ",", "}")))
  }

  // None when the literal is refused with a DecodingFailure that names the type and the reason.
  private def accepted(m: Member, literal: String): Option[String] =
    decodeValues(m, literal) match {
      case Left(failure: DecodingFailure) if failure.message.contains(s"${m.tpe} out of range") => None
      case Left(other)                                                                          => Some(s"${m.tpe}: $literal refused with $other")
      case Right(v)                                                                             => Some(s"${m.tpe}: $literal decoded as ${m.read(v)}")
    }

  private def assertRefused(m: Member, literals: List[String]): Assertion = {
    val failures = literals.flatMap(accepted(m, _))
    assert(failures.isEmpty, failures.mkString("; "))
  }

  members.foreach {
    m =>
      test(s"${m.tpe}: the least and the greatest value decode") {
        List(m.min, m.max).foreach {
          value =>
            wireForms(m, value).foreach(literal => assert(decodeValues(m, literal).map(m.read) == Right(value), s"${m.tpe}: $literal"))
        }
      }

      test(s"${m.tpe}: the value below the least is refused") {
        assertRefused(m, belowTheLeast(m))
      }

      test(s"${m.tpe}: the value above the greatest is refused") {
        assertRefused(m, wireForms(m, m.max + 1))
      }
  }

  // 2^32 + 1, 2^8 + 1, 2^16 + 1 and 2^64 + 1 each wrapped to 1; -1 wrapped to the greatest value
  // of an unsigned type.
  private val narrowed: List[(String, String)] = List(
    "i32" -> "4294967297",
    "i32" -> "18446744073709551617",
    "i08" -> "257",
    "i16" -> "65537",
    "i64" -> "18446744073709551617",
    "i64" -> "\"18446744073709551617\"",
    "u08" -> "257",
    "u16" -> "65537",
    "u32" -> "4294967297",
    "u64" -> "18446744073709551617",
    "u64" -> "\"18446744073709551617\"",
    "u08" -> "-1",
    "u16" -> "-1",
    "u32" -> "-1",
    "u64" -> "\"-1\"",
  )

  narrowed.foreach {
    case (tpe, literal) =>
      test(s"$tpe: $literal, which used to be narrowed into the range, is refused") {
        assertRefused(member(tpe), List(literal))
      }
  }

  // A writer with a signed carrier used to produce `u64` as a signed JSON number; documents written
  // that way keep decoding (docs/json-codecs.md, "64-bit integers").
  test("u64: a negative number is the legacy signed form and decodes as two's complement") {
    val u64 = member("u64")
    assert(decodeValues(u64, "-1").map(u64.read) == Right(u64.max))
    assert(decodeValues(u64, Long.MinValue.toString).map(u64.read) == Right(BigInt(Long.MaxValue) + 1))
  }

  // The JSON-number form of a 64-bit value, which older writers produced, decodes exactly;
  // 2^53 + 1 is the least positive integer that a double cannot hold.
  List("i64" -> "9007199254740993", "u64" -> "9007199254740993").foreach {
    case (tpe, literal) =>
      test(s"$tpe: the number $literal decodes exactly") {
        assert(decodeValues(member(tpe), literal).map(member(tpe).read) == Right(BigInt(literal)))
      }
  }

  private val keys: List[Key] = List(
    Key("mi08", "i08", BigInt(Byte.MinValue.toInt), BigInt(Byte.MaxValue.toInt), v => v.mi08.keySet.map(k => BigInt(k.toInt))),
    Key("mi16", "i16", BigInt(Short.MinValue.toInt), BigInt(Short.MaxValue.toInt), v => v.mi16.keySet.map(k => BigInt(k.toInt))),
    Key("mi32", "i32", BigInt(Int.MinValue), BigInt(Int.MaxValue), v => v.mi32.keySet.map(k => BigInt(k))),
    Key("mi64", "i64", BigInt(Long.MinValue), BigInt(Long.MaxValue), v => v.mi64.keySet.map(k => BigInt(k))),
    Key("mu08", "u08", BigInt(0), unsignedMax(java.lang.Byte.SIZE), v => v.mu08.keySet.map(k => BigInt(java.lang.Byte.toUnsignedInt(k)))),
    Key("mu16", "u16", BigInt(0), unsignedMax(java.lang.Short.SIZE), v => v.mu16.keySet.map(k => BigInt(java.lang.Short.toUnsignedInt(k)))),
    Key("mu32", "u32", BigInt(0), unsignedMax(java.lang.Integer.SIZE), v => v.mu32.keySet.map(k => BigInt(java.lang.Integer.toUnsignedLong(k)))),
    Key("mu64", "u64", BigInt(0), unsignedMax(java.lang.Long.SIZE), v => v.mu64.keySet.map(k => BigInt(java.lang.Long.toUnsignedString(k)))),
  )

  private def decodeKeys(k: Key, key: BigInt): Either[Throwable, IntKeys] = decodeSpelledKey(k, key.toString)

  private def decodeSpelledKey(k: Key, key: String): Either[Throwable, IntKeys] = {
    val fields = keys.map(other => s""""${other.name}":${if (other.name == k.name) s"""{"$key":"v"}""" else "{}"}""")
    IntKeys_JsonCodec.instance.decode(ctx, json(fields.mkString("{", ",", "}")))
  }

  private def assertKeyRefused(k: Key, key: BigInt): Assertion =
    decodeKeys(k, key) match {
      case Left(_)  => succeed
      case Right(v) => fail(s"${k.tpe}: key $key decoded as ${k.read(v).mkString(", ")}")
    }

  keys.foreach {
    k =>
      test(s"${k.tpe}: the least and the greatest map key decode") {
        List(k.min, k.max).foreach(key => assert(decodeKeys(k, key).map(k.read) == Right(Set(key)), s"${k.tpe}: key $key"))
      }

      test(s"${k.tpe}: the map key below the least is refused") {
        assertKeyRefused(k, k.min - 1)
      }

      test(s"${k.tpe}: the map key above the greatest is refused") {
        assertKeyRefused(k, k.max + 1)
      }
  }

  // `Byte.parseByte` and its like, which read the keys of `u08`, `u16` and `u32` before they were
  // held to the unsigned range, take a sign and leading zeros; so does `BigInt`, which reads them now.
  test("an unsigned map key with a plus sign, with leading zeros or spelled -0 decodes as before") {
    for {
      k                 <- keys.filter(_.tpe.startsWith("u"))
      (spelling, value) <- List("+7" -> 7, "007" -> 7, "-0" -> 0)
    } assert(decodeSpelledKey(k, spelling).map(k.read) == Right(Set(BigInt(value))), s"${k.tpe}: key $spelling")
  }

  // The carrier of an unsigned type is signed, and its greatest value is -1 there; the key on the
  // wire is the unsigned decimal form, which is what every other backend writes and reads.
  test("the greatest key of every unsigned type is written in its unsigned decimal form") {
    val greatest = IntKeys(
      mi08 = Map.empty,
      mi16 = Map.empty,
      mi32 = Map.empty,
      mi64 = Map.empty,
      mu08 = Map(-1.toByte -> "v"),
      mu16 = Map(-1.toShort -> "v"),
      mu32 = Map(-1 -> "v"),
      mu64 = Map(-1L -> "v"),
    )
    val written = IntKeys_JsonCodec.instance.encode(ctx, greatest)
    val keysOf  = keys.filter(_.tpe.startsWith("u")).map(k => k.tpe -> written.hcursor.downField(k.name).keys.map(_.toList))
    assert(keysOf == keys.filter(_.tpe.startsWith("u")).map(k => k.tpe -> Some(List(k.max.toString))))
    assert(IntKeys_JsonCodec.instance.decode(ctx, written) == Right(greatest))
  }
}
