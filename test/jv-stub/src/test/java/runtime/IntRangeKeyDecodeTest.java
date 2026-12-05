// A map key outside the range of its type is a decode failure, never another value
// (docs/json-codecs.md, "Integer ranges").
//
// The my.ok.intrange fixture has no map keyed by u08, u16 or u32 (IntRangeDecodeTest covers the
// key types it has), so the decoders the generated codecs call for those keys are exercised here.
package runtime;

import baboon.runtime.shared.BaboonCodecException;
import baboon.runtime.shared.BaboonJsonCodec;
import org.junit.jupiter.api.Test;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

public class IntRangeKeyDecodeTest {

    private static void assertRefused(String tpe, Runnable decode) {
        var failure = assertThrows(BaboonCodecException.DecoderFailure.class, decode::run);
        assertTrue(failure.getMessage().contains(tpe + " out of range"), failure.getMessage());
    }

    @Test
    void theLeastAndTheGreatestKeyDecode() {
        assertEquals(0, BaboonJsonCodec.decodeKeyU08("0"));
        assertEquals(255, BaboonJsonCodec.decodeKeyU08("255"));
        assertEquals(0, BaboonJsonCodec.decodeKeyU16("0"));
        assertEquals(65535, BaboonJsonCodec.decodeKeyU16("65535"));
        assertEquals(0L, BaboonJsonCodec.decodeKeyU32("0"));
        assertEquals(4294967295L, BaboonJsonCodec.decodeKeyU32("4294967295"));
    }

    @Test
    void theKeyBelowTheLeastIsRefused() {
        assertRefused("u08", () -> BaboonJsonCodec.decodeKeyU08("-1"));
        assertRefused("u16", () -> BaboonJsonCodec.decodeKeyU16("-1"));
        assertRefused("u32", () -> BaboonJsonCodec.decodeKeyU32("-1"));
    }

    @Test
    void theKeyAboveTheGreatestIsRefused() {
        assertRefused("u08", () -> BaboonJsonCodec.decodeKeyU08("256"));
        assertRefused("u16", () -> BaboonJsonCodec.decodeKeyU16("65536"));
        assertRefused("u32", () -> BaboonJsonCodec.decodeKeyU32("4294967296"));
    }

    // 2^64 + 1 wraps to 1 when narrowed. It is beyond the carrier, whose parser refuses it.
    @Test
    void aKeyThatNarrowingWouldBringIntoTheRangeIsRefused() {
        assertThrows(RuntimeException.class, () -> BaboonJsonCodec.decodeKeyU08("18446744073709551617"));
        assertThrows(RuntimeException.class, () -> BaboonJsonCodec.decodeKeyU16("18446744073709551617"));
        assertThrows(RuntimeException.class, () -> BaboonJsonCodec.decodeKeyU32("18446744073709551617"));
    }
}
