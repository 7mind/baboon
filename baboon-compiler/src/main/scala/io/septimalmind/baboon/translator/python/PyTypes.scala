package io.septimalmind.baboon.translator.python

import io.septimalmind.baboon.translator.python.PyValue.{PyModuleId, PyType}

object PyTypes {
  // baboon

  // baboon modules
  val pyBaboonSharedRuntimeModule: PyModuleId      = PyModuleId(s"baboon_runtime_shared")
  val pyBaboonCodecsModule: PyModuleId             = PyModuleId(s"baboon_codecs")
  val pyBaboonConversionsModule: PyModuleId        = PyModuleId(s"baboon_conversions")
  val pyBaboonAnyOpaqueModule: PyModuleId          = PyModuleId(s"baboon_any_opaque")
  val pyBaboonExceptionsModule: PyModuleId         = PyModuleId(s"baboon_exceptions")
  val pyCrossLanguageFixturePathModule: PyModuleId = PyModuleId(s"cross_language_fixture_path")

  // python modules
  val pyBuiltins: PyModuleId       = PyModuleId("builtins")
  val pyUUUIDModule: PyModuleId    = PyModuleId("uuid")
  val pyDateTimeModule: PyModuleId = PyModuleId("datetime")
  val pyTypingModule: PyModuleId   = PyModuleId("typing")
  val pyEnumModule: PyModuleId     = PyModuleId("enum")
  val pyAbcModule: PyModuleId      = PyModuleId("abc")
  val pyJson: PyModuleId           = PyModuleId("json")
  val pyFuncTools: PyModuleId      = PyModuleId("functools")
  val pyUnittest: PyModuleId       = PyModuleId("unittest")
  val pyIO: PyModuleId             = PyModuleId("io")
  val pyDecimalModule: PyModuleId  = PyModuleId("decimal")
  val pyCollections: PyModuleId    = PyModuleId("collections")

  // python external modules
  val pydantic: PyModuleId     = PyModuleId("pydantic")
  val pydanticCore: PyModuleId = PyModuleId("pydantic_core")

  // baboon meta
  val baboonMeta: PyType            = PyType(pyBaboonSharedRuntimeModule, "BaboonMeta")
  val baboonGenerated: PyType       = PyType(pyBaboonSharedRuntimeModule, "BaboonGenerated")
  val baboonGeneratedLatest: PyType = PyType(pyBaboonSharedRuntimeModule, "BaboonGeneratedLatest")
  val baboonAdtMemberMeta: PyType   = PyType(pyBaboonSharedRuntimeModule, "BaboonAdtMemberMeta")

  // baboon codecs
  def abstractBaboonCodecs(id: String): PyType = PyType(pyBaboonCodecsModule, s"AbstractBaboon${id.capitalize}Codecs")
  val baboonCodecContext: PyType               = PyType(pyBaboonCodecsModule, "BaboonCodecContext")
  val baboonBinCodecIndexed: PyType            = PyType(pyBaboonCodecsModule, "BaboonBinCodecIndexed")

  val baboonJsonCodec: PyType                      = PyType(pyBaboonCodecsModule, "BaboonJsonCodec")
  val baboonJsonCodecBase: PyType                  = PyType(pyBaboonCodecsModule, "BaboonJsonCodec")
  val baboonJsonCodecBaseGenerated: PyType         = PyType(pyBaboonCodecsModule, "BaboonJsonCodecGenerated")
  val baboonJsonCodecBaseGeneratedAdt: PyType      = PyType(pyBaboonCodecsModule, "BaboonJsonCodecGeneratedAdt")
  val baboonJsonCodecNoEncoder: PyType             = PyType(pyBaboonCodecsModule, "NoJsonEncoder")
  val baboonJsonCodecNoEncoderGenerated: PyType    = PyType(pyBaboonCodecsModule, "NoJsonEncoderGenerated")
  val baboonJsonCodecNoEncoderGeneratedAdt: PyType = PyType(pyBaboonCodecsModule, "NoJsonEncoderGeneratedAdt")

  val baboonBinCodec: PyType                      = PyType(pyBaboonCodecsModule, "BaboonBinCodec")
  val baboonBinCodecBase: PyType                  = PyType(pyBaboonCodecsModule, "BaboonBinCodecBase")
  val baboonBinCodecGenerated: PyType             = PyType(pyBaboonCodecsModule, "BaboonBinCodecGenerated")
  val baboonBinCodecGeneratedAdt: PyType          = PyType(pyBaboonCodecsModule, "BaboonBinCodecGeneratedAdt")
  val baboonBinCodecNoEncoder: PyType             = PyType(pyBaboonCodecsModule, "NoBinEncoder")
  val baboonBinCodecNoEncoderGenerated: PyType    = PyType(pyBaboonCodecsModule, "NoBinEncoderGenerated")
  val baboonBinCodecNoEncoderGeneratedAdt: PyType = PyType(pyBaboonCodecsModule, "NoBinEncoderGeneratedAdt")

  // baboon conversions
  val abstractConversion: PyType        = PyType(pyBaboonConversionsModule, "AbstractConversion")
  val baboonAbstractConversion: PyType  = PyType(pyBaboonConversionsModule, "AbstractConversion")
  val baboonAbstractConversions: PyType = PyType(pyBaboonConversionsModule, "AbstractBaboonConversions")

  // baboon types
  val deprecated: PyType               = PyType(pyBaboonSharedRuntimeModule, "deprecated")
  val baboonFixture: PyType            = PyType(pyBaboonSharedRuntimeModule, "Fixture")
  val baboonLEDataOutputStream: PyType = PyType(pyBaboonSharedRuntimeModule, "LEDataOutputStream")
  val baboonLEDataInputStream: PyType  = PyType(pyBaboonSharedRuntimeModule, "LEDataInputStream")
  val baboonLazy: PyType               = PyType(pyBaboonSharedRuntimeModule, "Lazy")

  // baboon identifier-repr runtime helpers (PR-57d)
  val pyBaboonIdReprModule: PyModuleId   = PyModuleId("baboon_identifier_repr")
  val baboonIdReprCursor: PyType         = PyType(pyBaboonIdReprModule, "BaboonIdReprCursor")
  val baboonIdReprEscapeStr: PyType      = PyType(pyBaboonIdReprModule, "escape_str")
  val baboonIdReprBytesToHex: PyType     = PyType(pyBaboonIdReprModule, "bytes_to_hex")
  val baboonIdReprTsuToString: PyType    = PyType(pyBaboonIdReprModule, "tsu_to_string")
  val baboonIdReprTsoToString: PyType    = PyType(pyBaboonIdReprModule, "tso_to_string")
  val baboonIdReprU64ToString: PyType    = PyType(pyBaboonIdReprModule, "u64_to_string")
  val baboonIdReprBitToString: PyType    = PyType(pyBaboonIdReprModule, "bit_to_string")
  val baboonIdReprParseTsu: PyType       = PyType(pyBaboonIdReprModule, "parse_tsu_repr")
  val baboonIdReprParseTso: PyType       = PyType(pyBaboonIdReprModule, "parse_tso_repr")
  val baboonIdReprParseBytesHex: PyType  = PyType(pyBaboonIdReprModule, "parse_bytes_hex")
  val baboonIdReprParseBit: PyType       = PyType(pyBaboonIdReprModule, "parse_bit")
  val baboonIdReprIsCanonicalUid: PyType = PyType(pyBaboonIdReprModule, "is_canonical_uid")
  val baboonIdReprParseHeader: PyType    = PyType(pyBaboonIdReprModule, "parse_header")
  val baboonIdReprParseFieldName: PyType = PyType(pyBaboonIdReprModule, "parse_field_name")

  // baboon `any` opaque
  val baboonAnyOpaque: PyType     = PyType(pyBaboonAnyOpaqueModule, "AnyOpaque")
  val baboonAnyOpaqueUeba: PyType = PyType(pyBaboonAnyOpaqueModule, "AnyOpaqueUeba")
  val baboonAnyOpaqueJson: PyType = PyType(pyBaboonAnyOpaqueModule, "AnyOpaqueJson")
  val baboonAnyMeta: PyType       = PyType(pyBaboonAnyOpaqueModule, "AnyMeta")
  val baboonAnyMetaCodec: PyType  = PyType(pyBaboonAnyOpaqueModule, "AnyMetaCodec")

  // baboon exceptions
  val baboonCodecException: PyType = PyType(pyBaboonExceptionsModule, "BaboonCodecException")

  // baboon facade
  val pyBaboonCodecsFacadeModule: PyModuleId = PyModuleId("baboon_codecs_facade")
  val baboonCodecsFacade: PyType             = PyType(pyBaboonCodecsFacadeModule, "BaboonCodecsFacade")
  val baboonDomainVersion: PyType            = PyType(pyBaboonSharedRuntimeModule, "BaboonDomainVersion")

  // cross-language fixture helpers (test scope)
  val pyCrossLanguageFixturePath: PyType =
    PyType(pyCrossLanguageFixturePathModule, "cross_language_fixture_path")
  val pyAssertCrossLanguageFixtureRootExists: PyType =
    PyType(pyCrossLanguageFixturePathModule, "assert_cross_language_fixture_root_exists")

  // python

  // builtins
  val pyInt          = PyType(pyBuiltins, "int")
  // `Annotated[int, Field(ge=..., le=...)]` — an `int` bounded by the range of the type; see the
  // aliases in baboon_runtime_shared.py and docs/json-codecs.md, "Integer ranges".
  val pyI08          = PyType(pyBaboonSharedRuntimeModule, "BaboonI08")
  val pyI16          = PyType(pyBaboonSharedRuntimeModule, "BaboonI16")
  val pyI32          = PyType(pyBaboonSharedRuntimeModule, "BaboonI32")
  val pyU08          = PyType(pyBaboonSharedRuntimeModule, "BaboonU08")
  val pyU16          = PyType(pyBaboonSharedRuntimeModule, "BaboonU16")
  val pyU32          = PyType(pyBaboonSharedRuntimeModule, "BaboonU32")
  // The same with `PlainSerializer(str, ..., when_used="json")` — docs/json-codecs.md, "64-bit integers".
  val pyI64          = PyType(pyBaboonSharedRuntimeModule, "BaboonI64")
  val pyU64          = PyType(pyBaboonSharedRuntimeModule, "BaboonU64")
  // `Annotated[bytes, ...]` — hex string on the JSON wire, see baboon_runtime_shared.py.
  val pyBaboonBytes  = PyType(pyBaboonSharedRuntimeModule, "BaboonBytes")
  val pyBytesFromHex = PyType(pyBaboonSharedRuntimeModule, "bytes_from_hex")
  val pyIntFromJson  = PyType(pyBaboonSharedRuntimeModule, "int_from_json")
  val pyIntInRange   = PyType(pyBaboonSharedRuntimeModule, "int_in_range")
  val pyFloat        = PyType(pyBuiltins, "float")
  val pyDecimal      = PyType(pyDecimalModule, "Decimal")
  val pyBool         = PyType(pyBuiltins, "bool")
  val pyStr          = PyType(pyBuiltins, "str")
  val pyType         = PyType(pyBuiltins, "type")
  val pyDict         = PyType(pyBuiltins, "dict")
  val pySet          = PyType(pyBuiltins, "set")
  val pyList         = PyType(pyBuiltins, "list")
  val pyClassMethod  = PyType(pyBuiltins, "classmethod")
  val pyStaticMethod = PyType(pyBuiltins, "staticmethod")
  val pyProperty     = PyType(pyBuiltins, "property")

  // unittest
  val pyTestCase = PyType(pyUnittest, "TestCase")

  // io
  val pyBytesIO = PyType(pyIO, "BytesIO")

  // functools
  val pyCache = PyType(pyFuncTools, "cache")

  // pydantic
  val pydanticField           = PyType(pydantic, "Field")
  val pydanticBaseModel       = PyType(pydantic, "BaseModel")
  val pydanticConfigDict      = PyType(pydantic, "ConfigDict")
  val pydanticModelSerializer = PyType(pydantic, "model_serializer")
  val pydanticModelValidator  = PyType(pydantic, "model_validator")

  // typing
  val pyOpt      = PyType(pyTypingModule, "Optional")
  val pyOverride = PyType(pyTypingModule, "override")
  val pyClassVar = PyType(pyTypingModule, "ClassVar")
  val pyAny      = PyType(pyTypingModule, "Any")
  val pyProtocol  = PyType(pyTypingModule, "Protocol")
  val pyCallable  = PyType(pyTypingModule, "Callable")
  val pyAwaitable = PyType(pyTypingModule, "Awaitable")
  val pyGeneric   = PyType(pyTypingModule, "Generic")
  val pyTypeVar   = PyType(pyTypingModule, "TypeVar")

  // json
  val pyJsonDumps = PyType(pyJson, "dumps")
  val pyJsonLoads = PyType(pyJson, "loads")

  // pydantic_core
  val pyToJsonablePython: PyType = PyType(pydanticCore, "to_jsonable_python")

  // uuid
  val pyUuid = PyType(pyUUUIDModule, "UUID")

  // datetime
  val pyDateTime = PyType(pyDateTimeModule, "datetime")

  // enum
  val pyEnum = PyType(pyEnumModule, "Enum")

  // abc
  val pyABC: PyType    = PyType(pyAbcModule, "ABC")
  val pyAbstractMethod = PyType(pyAbcModule, "abstractmethod")

  // collections
  val pyDefaultDict: PyType = PyType(pyCollections, "defaultdict")

  // baboon service wiring
  val pyBaboonServiceWiringModule: PyModuleId = PyModuleId("baboon_service_wiring")
  val baboonMethodId: PyType                  = PyType(pyBaboonServiceWiringModule, "BaboonMethodId")
  val baboonWiringError: PyType               = PyType(pyBaboonServiceWiringModule, "BaboonWiringError")
  val baboonNoMatchingMethod: PyType          = PyType(pyBaboonServiceWiringModule, "NoMatchingMethod")
  val baboonNoMatchingService: PyType         = PyType(pyBaboonServiceWiringModule, "NoMatchingService")
  val baboonDuplicateService: PyType          = PyType(pyBaboonServiceWiringModule, "DuplicateService")
  val baboonDecoderFailed: PyType             = PyType(pyBaboonServiceWiringModule, "DecoderFailed")
  val baboonEncoderFailed: PyType             = PyType(pyBaboonServiceWiringModule, "EncoderFailed")
  val baboonCallFailed: PyType                = PyType(pyBaboonServiceWiringModule, "CallFailed")
  val baboonWiringException: PyType           = PyType(pyBaboonServiceWiringModule, "BaboonWiringException")
  val baboonEitherType: PyType                = PyType(pyBaboonServiceWiringModule, "BaboonEither")
  val baboonLeftType: PyType                  = PyType(pyBaboonServiceWiringModule, "BaboonLeft")
  val baboonRightType: PyType                 = PyType(pyBaboonServiceWiringModule, "BaboonRight")
  val ibaboonJsonService: PyType              = PyType(pyBaboonServiceWiringModule, "IBaboonJsonService")
  val ibaboonUebaService: PyType              = PyType(pyBaboonServiceWiringModule, "IBaboonUebaService")
  val baboonJsonMuxer: PyType                 = PyType(pyBaboonServiceWiringModule, "JsonMuxer")
  val baboonUebaMuxer: PyType                 = PyType(pyBaboonServiceWiringModule, "UebaMuxer")
  // Context-carrying variants (abstract/concrete service-context modes only).
  val ibaboonJsonServiceCtx: PyType           = PyType(pyBaboonServiceWiringModule, "IBaboonJsonServiceCtx")
  val ibaboonUebaServiceCtx: PyType           = PyType(pyBaboonServiceWiringModule, "IBaboonUebaServiceCtx")
  val baboonJsonMuxerCtx: PyType              = PyType(pyBaboonServiceWiringModule, "JsonMuxerCtx")
  val baboonUebaMuxerCtx: PyType              = PyType(pyBaboonServiceWiringModule, "UebaMuxerCtx")
}
