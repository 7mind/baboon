package io.septimalmind.baboon.translator.scl
import io.septimalmind.baboon.translator.scl.ScValue.{ScPackageId, ScType}
import izumi.fundamentals.collections.nonempty.NEList

object ScTypes {
  // baboon packages
  val baboonRuntimePkg: ScPackageId = parseScPkg("_root_.baboon.runtime.shared")
  val baboonFixturePkg: ScPackageId = parseScPkg("_root_.baboon.fixture")

  // baboon metadata
  val iBaboonGenerated: ScType       = ScType(baboonRuntimePkg, "BaboonGenerated")
  val iBaboonAdtMemberMeta: ScType   = ScType(baboonRuntimePkg, "BaboonAdtMemberMeta")
  val iBaboonGeneratedLatest: ScType = ScType(baboonRuntimePkg, "BaboonGeneratedLatest")
  val baboonEnum: ScType             = ScType(baboonRuntimePkg, "BaboonEnum")
  val baboonMeta: ScType             = ScType(baboonRuntimePkg, "BaboonMeta")

  // baboon codecs types
  val baboonJsonCodec: ScType                      = ScType(baboonRuntimePkg, "BaboonJsonCodec")
  val baboonJsonCodecBase: ScType                  = ScType(baboonRuntimePkg, "Base", Some("BaboonJsonCodec"))
  val baboonJsonCodecBaseGenerated: ScType         = ScType(baboonRuntimePkg, "BaseGenerated", Some("BaboonJsonCodec"))
  val baboonJsonCodecBaseGeneratedAdt: ScType      = ScType(baboonRuntimePkg, "BaseGeneratedAdt", Some("BaboonJsonCodec"))
  val baboonJsonCodecNoEncoder: ScType             = ScType(baboonRuntimePkg, "NoEncoder", Some("BaboonJsonCodec"))
  val baboonJsonCodecNoEncoderGenerated: ScType    = ScType(baboonRuntimePkg, "NoEncoderGenerated", Some("BaboonJsonCodec"))
  val baboonJsonCodecNoEncoderGeneratedAdt: ScType = ScType(baboonRuntimePkg, "NoEncoderGeneratedAdt", Some("BaboonJsonCodec"))

  val baboonDecodeLong                      = ScType(baboonRuntimePkg, "decodeLong", Some("BaboonJsonCodec"))
  val baboonDecodeByte: ScType              = ScType(baboonRuntimePkg, "decodeByte", Some("BaboonJsonCodec"))
  val baboonDecodeShort: ScType             = ScType(baboonRuntimePkg, "decodeShort", Some("BaboonJsonCodec"))
  val baboonDecodeInt: ScType               = ScType(baboonRuntimePkg, "decodeInt", Some("BaboonJsonCodec"))
  val baboonDecodeU08: ScType               = ScType(baboonRuntimePkg, "decodeU08", Some("BaboonJsonCodec"))
  val baboonDecodeU16: ScType               = ScType(baboonRuntimePkg, "decodeU16", Some("BaboonJsonCodec"))
  val baboonDecodeU32: ScType               = ScType(baboonRuntimePkg, "decodeU32", Some("BaboonJsonCodec"))
  val baboonDecodeU64: ScType               = ScType(baboonRuntimePkg, "decodeU64", Some("BaboonJsonCodec"))
  val baboonDecodeTsu: ScType               = ScType(baboonRuntimePkg, "decodeTsu", Some("BaboonJsonCodec"))
  val baboonDecodeTso: ScType               = ScType(baboonRuntimePkg, "decodeTso", Some("BaboonJsonCodec"))
  val baboonDecodeByteString: ScType        = ScType(baboonRuntimePkg, "decodeByteString", Some("BaboonJsonCodec"))
  val baboonDecodeKeyBoolean: ScType        = ScType(baboonRuntimePkg, "decodeKeyBoolean", Some("BaboonJsonCodec"))
  val baboonDecodeKeyFloat: ScType          = ScType(baboonRuntimePkg, "decodeKeyFloat", Some("BaboonJsonCodec"))
  val baboonDecodeKeyBigDecimal: ScType     = ScType(baboonRuntimePkg, "decodeKeyBigDecimal", Some("BaboonJsonCodec"))
  val baboonDecodeBigDecimalLenient: ScType = ScType(baboonRuntimePkg, "decodeBigDecimalLenient", Some("BaboonJsonCodec"))
  val baboonDecodeKeyTso: ScType            = ScType(baboonRuntimePkg, "decodeKeyTso", Some("BaboonJsonCodec"))
  val baboonDecodeKeyTsu: ScType            = ScType(baboonRuntimePkg, "decodeKeyTsu", Some("BaboonJsonCodec"))
  val baboonDecodeKeyByteString: ScType     = ScType(baboonRuntimePkg, "decodeKeyByteString", Some("BaboonJsonCodec"))
  val baboonDecodeKeyU08: ScType            = ScType(baboonRuntimePkg, "decodeKeyU08", Some("BaboonJsonCodec"))
  val baboonDecodeKeyU16: ScType            = ScType(baboonRuntimePkg, "decodeKeyU16", Some("BaboonJsonCodec"))
  val baboonDecodeKeyU32: ScType            = ScType(baboonRuntimePkg, "decodeKeyU32", Some("BaboonJsonCodec"))
  val baboonDecodeKeyU64: ScType            = ScType(baboonRuntimePkg, "decodeKeyU64", Some("BaboonJsonCodec"))

  val baboonBinCodec: ScType                      = ScType(baboonRuntimePkg, "BaboonBinCodec")
  val baboonBinCodecBase: ScType                  = ScType(baboonRuntimePkg, "Base", Some("BaboonBinCodec"))
  val baboonBinCodecBaseGenerated: ScType         = ScType(baboonRuntimePkg, "BaseGenerated", Some("BaboonBinCodec"))
  val baboonBinCodecBaseGeneratedAdt: ScType      = ScType(baboonRuntimePkg, "BaseGeneratedAdt", Some("BaboonBinCodec"))
  val baboonBinCodecNoEncoder: ScType             = ScType(baboonRuntimePkg, "NoEncoder", Some("BaboonBinCodec"))
  val baboonBinCodecNoEncoderGenerated: ScType    = ScType(baboonRuntimePkg, "NoEncoderGenerated", Some("BaboonBinCodec"))
  val baboonBinCodecNoEncoderGeneratedAdt: ScType = ScType(baboonRuntimePkg, "NoEncoderGeneratedAdt", Some("BaboonBinCodec"))

  // baboon types
  val baboonBinCodecIndexed: ScType           = ScType(baboonRuntimePkg, "BaboonBinCodecIndexed")
  val baboonCodecContext: ScType              = ScType(baboonRuntimePkg, "BaboonCodecContext")
  def abstractBaboonCodec(id: String): ScType = ScType(baboonRuntimePkg, s"AbstractBaboon${id}Codecs")
  val binaryInput: ScType                     = ScType(baboonRuntimePkg, "LEDataInputStream")
  val binaryOutput: ScType                    = ScType(baboonRuntimePkg, "LEDataOutputStream")
  val baboonTimeFormats: ScType               = ScType(baboonRuntimePkg, "BaboonTimeFormats")
  val baboonLazy: ScType                      = ScType(baboonRuntimePkg, "Lazy")
  val baboonBinTools: ScType                  = ScType(baboonRuntimePkg, "BaboonBinTools")
  val scByteString: ScType                    = ScType(baboonRuntimePkg, "ByteString")
  val baboonRandom: ScType                    = ScType(baboonFixturePkg, "BaboonRandom")
  val baboonIdRepr: ScType                    = ScType(baboonRuntimePkg, "IdentifierRepr")
  val baboonIdReprCursor: ScType              = ScType(baboonRuntimePkg, "Cursor", Some("IdentifierRepr"))

  // baboon `any` opaque field runtime types (PR 2.1)
  val baboonAnyOpaque: ScType      = ScType(baboonRuntimePkg, "AnyOpaque")
  val baboonAnyOpaqueUeba: ScType  = ScType(baboonRuntimePkg, "AnyOpaqueUeba")
  val baboonAnyOpaqueJson: ScType  = ScType(baboonRuntimePkg, "AnyOpaqueJson")
  val baboonAnyMeta: ScType        = ScType(baboonRuntimePkg, "AnyMeta")
  val baboonAnyMetaCodec: ScType   = ScType(baboonRuntimePkg, "AnyMetaCodec")
  val baboonAnyJsonCodec: ScType   = ScType(baboonRuntimePkg, "BaboonAnyJsonCodec")
  val baboonAnyBinCodec: ScType    = ScType(baboonRuntimePkg, "BaboonAnyBinCodec")
  val baboonCodecException: ScType = ScType(baboonRuntimePkg, "BaboonCodecException")

  // baboon service wiring types
  val baboonMethodId: ScType        = ScType(baboonRuntimePkg, "BaboonMethodId")
  val baboonWiringError: ScType     = ScType(baboonRuntimePkg, "BaboonWiringError")
  val baboonWiringException: ScType = ScType(baboonRuntimePkg, "BaboonWiringException")
  val ibaboonJsonService: ScType    = ScType(baboonRuntimePkg, "IBaboonJsonService")
  val ibaboonUebaService: ScType    = ScType(baboonRuntimePkg, "IBaboonUebaService")
  val ibaboonJsonServiceCtx: ScType = ScType(baboonRuntimePkg, "IBaboonJsonServiceCtx")
  val ibaboonUebaServiceCtx: ScType = ScType(baboonRuntimePkg, "IBaboonUebaServiceCtx")
  val baboonJsonMuxer: ScType       = ScType(baboonRuntimePkg, "JsonMuxer")
  val baboonUebaMuxer: ScType       = ScType(baboonRuntimePkg, "UebaMuxer")

  // baboon conversions
  val baboonAbstractConversion  = ScType(baboonRuntimePkg, "AbstractConversion")
  val baboonAbstractConversions = ScType(baboonRuntimePkg, "AbstractBaboonConversions")

  // baboon facade
  val baboonCodecsFacade  = ScType(baboonRuntimePkg, "BaboonCodecsFacade")
  val baboonDomainVersion = ScType(baboonRuntimePkg, "BaboonDomainVersion")

  // scala

  val scalaPkg: ScPackageId = parseScPkg("_root_.scala")

  val deprecated: ScType = ScType(scalaPkg, "deprecated", predef = true)

  val scBoolean: ScType    = ScType(scalaPkg, "Boolean", predef = true)
  val scByte: ScType       = ScType(scalaPkg, "Byte", predef = true)
  val scShort: ScType      = ScType(scalaPkg, "Short", predef = true)
  val scInt: ScType        = ScType(scalaPkg, "Int", predef = true)
  val scLong: ScType       = ScType(scalaPkg, "Long", predef = true)
  val scFloat: ScType      = ScType(scalaPkg, "Float", predef = true)
  val scDouble: ScType     = ScType(scalaPkg, "Double", predef = true)
  val scBigDecimal: ScType = ScType(scalaPkg, "BigDecimal", predef = true)
  val scUnit: ScType       = ScType(scalaPkg, "Unit", predef = true)
  val scArray: ScType      = ScType(scalaPkg, "Array", predef = true)

  // Scala collection types
  val scOption: ScType = ScType(scalaPkg, "Option", predef = true)

  // immutable collections
  val scalaCollImmuPkg: ScPackageId = parseScPkg("scala.collection.immutable")
  val scList: ScType                = ScType(scalaCollImmuPkg, "List", predef = true)
  val scSet: ScType                 = ScType(scalaCollImmuPkg, "Set", predef = true)
  val scMap: ScType                 = ScType(scalaCollImmuPkg, "Map", predef = true)

  // mutable collections
  val scalaCollMutPkg: ScPackageId = parseScPkg("scala.collection.mutable")
  val scMutMap: ScType             = ScType(scalaCollMutPkg, "Map", predef = true)

  // util
  val scalaUtilPkg: ScPackageId = parseScPkg("scala.util")
  val scEither: ScType          = ScType(scalaUtilPkg, "Either", predef = true)
  val scTry: ScType             = ScType(scalaUtilPkg, "Try")

  // scalatest
  val scalatestPkg: ScPackageId     = parseScPkg("org.scalatest.flatspec")
  val anyFlatSpec: ScType           = ScType(scalatestPkg, "AnyFlatSpec")
  val scalatestRootPkg: ScPackageId = parseScPkg("org.scalatest")
  val beforeAndAfterAll: ScType     = ScType(scalatestRootPkg, "BeforeAndAfterAll")

  // cross-language fixture helpers (test scope)
  val crossLanguageFixturePath: ScType =
    ScType(baboonRuntimePkg, "crossLanguageFixturePath", Some("CrossLanguageFixturePath"))
  val assertCrossLanguageFixtureRootExists: ScType =
    ScType(baboonRuntimePkg, "assertCrossLanguageFixtureRootExists", Some("CrossLanguageFixturePath"))

  // java

  // util
  val javaUtilPkg: ScPackageId = parseScPkg("java.util")
  val scUid: ScType            = ScType(javaUtilPkg, "UUID")

  // lang
  val javaLangPkg: ScPackageId             = parseScPkg("java.lang")
  val scString: ScType                     = ScType(javaLangPkg, "String", predef = true)
  val genericException: ScType             = ScType(javaLangPkg, "RuntimeException", predef = true)
  val javaClass: ScType                    = ScType(javaLangPkg, "Class", predef = true)
  val javaThrowable: ScType                = ScType(javaLangPkg, "Throwable", predef = true)
  val javaIllegalArgumentException: ScType = ScType(javaLangPkg, "IllegalArgumentException", predef = true)

  // time
  val javaTimePkg: ScPackageId = parseScPkg("java.time")
  val scTime: ScType           = ScType(javaTimePkg, "OffsetDateTime")

  // io
  val javaIoPkg: ScPackageId        = parseScPkg("java.io")
  val byteArrayOutputStream: ScType = ScType(javaIoPkg, "ByteArrayOutputStream")
  val javaFile: ScType              = ScType(javaIoPkg, "File")

  // nio
  val javaNioFilePkg: ScPackageId = parseScPkg("java.nio.file")
  val javaNioFiles                = ScType(javaNioFilePkg, "Files")

  val javaNioCharsetPkg: ScPackageId = parseScPkg("java.nio.charset")
  val javaNioStandardCharsets        = ScType(javaNioCharsetPkg, "StandardCharsets")

  // circe
  val scalaCirce: ScPackageId           = parseScPkg("io.circe")
  val scalaCirceDecoder: ScPackageId    = parseScPkg("io.circe.Decoder")
  val scalaCirceKeyDecoder: ScPackageId = parseScPkg("io.circe.KeyDecoder")

  val circeJson            = ScType(scalaCirce, "Json")
  val circeKeyDecoder      = ScType(scalaCirce, "KeyDecoder")
  val circeDecoder         = ScType(scalaCirce, "Decoder")
  val circeDecodingFailure = ScType(scalaCirce, "DecodingFailure")

  val circeDecodeBoolean    = ScType(scalaCirceDecoder, "decodeBoolean")
  val circeDecodeFloat      = ScType(scalaCirceDecoder, "decodeFloat")
  val circeDecodeDouble     = ScType(scalaCirceDecoder, "decodeDouble")
  val circeDecodeUuid       = ScType(scalaCirceDecoder, "decodeUUID")
  val circeDecodeString     = ScType(scalaCirceDecoder, "decodeString")
  val circeDecodeBigDecimal = ScType(scalaCirceDecoder, "decodeBigDecimal")

  val circeDecodeOption = ScType(scalaCirceDecoder, "decodeOption")
  val circeDecodeList   = ScType(scalaCirceDecoder, "decodeList")
  val circeDecodeSet    = ScType(scalaCirceDecoder, "decodeSet")
  val circeDecodeMap    = ScType(scalaCirceDecoder, "decodeMap")

  val circeDecodeKeyByte   = ScType(scalaCirceKeyDecoder, "decodeKeyByte")
  val circeDecodeKeyShort  = ScType(scalaCirceKeyDecoder, "decodeKeyShort")
  val circeDecodeKeyInt    = ScType(scalaCirceKeyDecoder, "decodeKeyInt")
  val circeDecodeKeyLong   = ScType(scalaCirceKeyDecoder, "decodeKeyLong")
  val circeDecodeKeyDouble = ScType(scalaCirceKeyDecoder, "decodeKeyDouble")
  val circeDecodeKeyUUID   = ScType(scalaCirceKeyDecoder, "decodeKeyUUID")
  val circeDecodeKeyString = ScType(scalaCirceKeyDecoder, "decodeKeyString")

  def parsePkg(pkg: String): NEList[String] = NEList.unsafeFrom(pkg.split('.').toList)
  def parseScPkg(pkg: String): ScPackageId  = ScPackageId(parsePkg(pkg))

  /** The full set of Scala reserved keywords. These cannot be used bare as identifiers and require
    * backtick quoting. Source: Scala 2 / Scala 3 language specification (keywords).
    * Note: `default` is NOT a Scala keyword.
    */
  val scReservedKeywords: Set[String] = Set(
    "abstract",
    "case",
    "catch",
    "class",
    "def",
    "do",
    "else",
    "extends",
    "false",
    "final",
    "finally",
    "for",
    "forSome",
    "if",
    "implicit",
    "import",
    "lazy",
    "match",
    "new",
    "null",
    "object",
    "override",
    "package",
    "private",
    "protected",
    "return",
    "sealed",
    "super",
    "this",
    "throw",
    "trait",
    "try",
    "true",
    "type",
    "val",
    "var",
    "while",
    "with",
    "yield",
    // Scala 3 soft keywords that can appear as identifiers in certain positions but are
    // safer to escape when used as field names:
    "then",
    "export",
    "given",
    "using",
    "inline",
    "transparent",
    "opaque",
    "open",
    "infix",
    "end",
  )

  /** Escape a Scala identifier with backtick quoting when it collides with a reserved keyword.
    * Backtick quoting is source-only and does not change the identifier's meaning or any wire
    * representation — `` `type` `` and `type` denote the same identifier to the compiler, but only
    * the former is a legal identifier when the bare form is a keyword. Idempotent for non-keywords.
    */
  def escapeScKeyword(identifier: String): String =
    if (scReservedKeywords.contains(identifier)) s"`$identifier`" else identifier
}
