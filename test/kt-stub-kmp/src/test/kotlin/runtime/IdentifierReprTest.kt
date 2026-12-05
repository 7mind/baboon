// PR-57b KMP-Kotlin per-stub identifier-repr tests.
//
// Although the stub project itself targets `kotlin("jvm")` for test execution,
// the generated code is multiplatform (`--kt-multiplatform=true`), so it uses
// kotlinx.datetime.Instant, BaboonOffsetDateTime, and kotlin.uuid.Uuid instead
// of java.time.OffsetDateTime / java.util.UUID. Tests therefore reference KMP
// types only, mirroring what production multiplatform consumers would write.
//
// Runs only from the rsync'd codegen copy under target/test-regular/kt-stub-kmp/.
//
// The cases shared with kt-stub are inherited from SharedIdentifierReprCases
// (test/kt-stub-shared-tests-overlay/, rsync'd into the same copy).

@file:OptIn(kotlin.uuid.ExperimentalUuidApi::class)

package runtime

import baboon.runtime.shared.BaboonIdentifierRepr
import baboon.runtime.shared.BaboonOffsetDateTime
import baboon.runtime.shared.ByteString
import baboon.runtime.shared.Either
import identifier.ok.LongId
import identifier.ok.LongIdCodec
import identifier.ok.Mixed
import identifier.ok.MixedCodec
import kotlin.uuid.Uuid
import kotlinx.datetime.Instant
import kotlinx.datetime.UtcOffset
import org.junit.jupiter.api.Assertions.assertEquals
import org.junit.jupiter.api.Assertions.assertFalse
import org.junit.jupiter.api.Assertions.assertTrue
import org.junit.jupiter.api.Test

class IdentifierReprTest : SharedIdentifierReprCases() {

    @Test
    fun longId_Roundtrip_Int64MinValue() {
        val src = LongId(Long.MIN_VALUE)
        val s = src.toString()
        assertEquals("LongId:1.0.0#x:-9223372036854775808", s)

        val parsed = LongIdCodec.parseRepr(s)
        assertTrue(parsed is Either.Right)
        assertEquals(src, (parsed as Either.Right).value)
    }

    @Test
    fun tsuToString_24Chars() {
        // kotlinx.datetime.Instant.parse accepts the 24-char form natively.
        val instant = Instant.parse("2026-04-29T12:34:56.789Z")
        val s = BaboonIdentifierRepr.tsuToString(instant)
        assertEquals(24, s.length)
        assertEquals("2026-04-29T12:34:56.789Z", s)
    }

    @Test
    fun tsoToString_29Chars_NeverZ() {
        val dt = BaboonOffsetDateTime(
            instant = Instant.parse("2026-04-29T10:34:56.789Z"),
            offset  = UtcOffset(seconds = 2 * 3600),
        )
        val s = BaboonIdentifierRepr.tsoToString(dt)
        assertEquals(29, s.length)
        assertEquals("2026-04-29T12:34:56.789+02:00", s)

        val utc = BaboonOffsetDateTime(
            instant = Instant.parse("2026-04-29T12:34:56.789Z"),
            offset  = UtcOffset(seconds = 0),
        )
        val sUtc = BaboonIdentifierRepr.tsoToString(utc)
        assertEquals("2026-04-29T12:34:56.789+00:00", sUtc)
        assertFalse(sUtc.contains("Z"), "tso must never use Z shorthand: $sUtc")
    }

    @Test
    fun mixed_Roundtrip_EmptyBytes_AndUtcTimes() {
        val src = Mixed(
            true,
            Uuid.parse("de7b9e1e-5c93-45fe-beec-da99994f629a"),
            ByteString.of(ByteArray(0)),
            Instant.parse("2026-04-29T12:34:56.789Z"),
            BaboonOffsetDateTime(
                instant = Instant.parse("2026-04-29T10:34:56.789Z"),
                offset  = UtcOffset(seconds = 2 * 3600),
            )
        )
        val s = src.toString()
        assertTrue(s.contains("Mixed:1.0.0#active:true:id:de7b9e1e-5c93-45fe-beec-da99994f629a:"),
            "Source: $s")
        assertTrue(s.contains(":payload::created:2026-04-29T12:34:56.789Z:scheduled:2026-04-29T12:34:56.789+02:00"),
            "Source: $s")

        val parsed = MixedCodec.parseRepr(s)
        assertTrue(parsed is Either.Right)
        val got = (parsed as Either.Right).value
        assertEquals(src.active, got.active)
        assertEquals(src.id, got.id)
        assertEquals(0, got.payload.underlyingUnsafe().size)
        assertEquals(src.created, got.created)
        assertEquals(src.scheduled, got.scheduled)
    }
}
