// NOTE: This test references generated runtime symbols emitted by the Kotlin
// codegen path (BaboonIdentifierRepr, ByteString, Either, plus identifier.ok.*
// types). It runs only from the rsync'd codegen copy under
// target/test-regular/kt-stub/. PR-57b mirror of Java's IdentifierReprTest.
//
// The cases shared with kt-stub-kmp are inherited from SharedIdentifierReprCases
// (test/kt-stub-shared-tests-overlay/, rsync'd into the same copy).
package runtime

import baboon.runtime.shared.BaboonIdentifierRepr
import baboon.runtime.shared.ByteString
import baboon.runtime.shared.Either
import identifier.ok.LongId
import identifier.ok.LongIdCodec
import identifier.ok.Mixed
import identifier.ok.MixedCodec
import org.junit.jupiter.api.Assertions.assertEquals
import org.junit.jupiter.api.Assertions.assertFalse
import org.junit.jupiter.api.Assertions.assertTrue
import org.junit.jupiter.api.Test
import java.time.OffsetDateTime
import java.time.ZoneOffset
import java.util.UUID

class IdentifierReprTest : SharedIdentifierReprCases() {

    // Spec §6.7: i64.MIN_VALUE renders as plain signed decimal.
    @Test
    fun longId_Roundtrip_Int64MinValue() {
        val src = LongId(Long.MIN_VALUE)
        val s = src.toString()
        assertEquals("LongId:1.0.0#x:-9223372036854775808", s)

        val parsed = LongIdCodec.parseRepr(s)
        assertTrue(parsed is Either.Right, "Expected Right; got: $parsed")
        assertEquals(src, (parsed as Either.Right).value)
    }

    @Test
    fun tsuToString_24Chars() {
        val dt = OffsetDateTime.of(2026, 4, 29, 12, 34, 56, 789_000_000, ZoneOffset.UTC)
        val s = BaboonIdentifierRepr.tsuToString(dt)
        assertEquals(24, s.length, "tsu format must be 24 chars")
        assertEquals("2026-04-29T12:34:56.789Z", s)
    }

    @Test
    fun tsoToString_29Chars_NeverZ() {
        val dt = OffsetDateTime.of(2026, 4, 29, 12, 34, 56, 789_000_000, ZoneOffset.ofHours(2))
        val s = BaboonIdentifierRepr.tsoToString(dt)
        assertEquals(29, s.length)
        assertEquals("2026-04-29T12:34:56.789+02:00", s)

        val utc = OffsetDateTime.of(2026, 4, 29, 12, 34, 56, 789_000_000, ZoneOffset.UTC)
        val sUtc = BaboonIdentifierRepr.tsoToString(utc)
        assertEquals("2026-04-29T12:34:56.789+00:00", sUtc)
        assertFalse(sUtc.contains("Z"), "tso must never use Z shorthand: $sUtc")
    }

    @Test
    fun mixed_Roundtrip_EmptyBytes_AndUtcTimes() {
        val src = Mixed(
            true,
            UUID.fromString("de7b9e1e-5c93-45fe-beec-da99994f629a"),
            ByteString.of(ByteArray(0)),
            OffsetDateTime.of(2026, 4, 29, 12, 34, 56, 789_000_000, ZoneOffset.UTC),
            OffsetDateTime.of(2026, 4, 29, 12, 34, 56, 789_000_000, ZoneOffset.ofHours(2))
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
