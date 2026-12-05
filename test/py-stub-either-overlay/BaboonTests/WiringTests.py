import unittest
import json
from io import BytesIO
from operator import attrgetter

from BaboonDefinitions.Generated.baboon_service_wiring import (
    BaboonMethodId, BaboonLeft, BaboonRight,
    JsonMuxer, UebaMuxer, BaboonWiringException, NoMatchingService, DuplicateService,
)
from BaboonDefinitions.Generated.baboon_codecs import BaboonCodecContext
from BaboonDefinitions.Generated.baboon_runtime_shared import LEDataInputStream, LEDataOutputStream
from BaboonDefinitions.Generated.testpkg.pkg0.BaboonServiceRt import BaboonServiceRtDefault
from BaboonDefinitions.Generated.testpkg.pkg0.I1_Wiring import I1_JsonService, I1_UebaService
from BaboonDefinitions.Generated.testpkg.pkg0.I2_Wiring import I2_JsonService, I2_UebaService
from BaboonDefinitions.Generated.testpkg.pkg0.i1.testcall.In import In as I1_In, In_UEBACodec as I1_In_UEBACodec
from BaboonDefinitions.Generated.testpkg.pkg0.i1.testcall.Out import Out_UEBACodec as I1_Out_UEBACodec
from BaboonDefinitions.Generated.testpkg.pkg0.i2.noerrcall.In import In as I2_In, In_UEBACodec as I2_In_UEBACodec
from BaboonDefinitions.Generated.testpkg.pkg0.i2.noerrcall.Out import Out_UEBACodec as I2_Out_UEBACodec
from BaboonTests.wiring_cases import WiringCases, MockI1, MockI2


class EitherWiringTests(WiringCases, unittest.TestCase):

    rt = BaboonServiceRtDefault()
    ok = BaboonRight
    err = BaboonLeft
    error_of = attrgetter("value")


# ==================== Cross-domain Muxer ====================
# A single muxer composes the I1 (errors mode) and I2 (no-err mode)
# services and routes each call by method.service_name.

class MuxerWiringTests(unittest.TestCase):

    ctx = BaboonCodecContext.default()
    rt = BaboonServiceRtDefault()

    def _json_muxer(self):
        return JsonMuxer(
            I1_JsonService(MockI1(BaboonRight), self.rt),
            I2_JsonService(MockI2(), self.rt),
        )

    def _ueba_muxer(self):
        return UebaMuxer(
            I1_UebaService(MockI1(BaboonRight), self.rt),
            I2_UebaService(MockI2(), self.rt),
        )

    def test_json_muxer_routes_to_i1(self):
        method = BaboonMethodId("I1", "testCall")
        result = self._json_muxer().invoke(method, "{}", self.ctx)
        self.assertIsInstance(result, BaboonRight)
        self.assertEqual(json.loads(result.value)["i00"], 42)

    def test_json_muxer_routes_to_i2(self):
        method = BaboonMethodId("I2", "noErrCall")
        result = self._json_muxer().invoke(method, '{"value": 123}', self.ctx)
        self.assertIsInstance(result, BaboonRight)
        self.assertEqual(json.loads(result.value)["result"], "result_123")

    def test_json_muxer_no_matching_service(self):
        method = BaboonMethodId("Nonexistent", "x")
        with self.assertRaises(BaboonWiringException) as cm:
            self._json_muxer().invoke(method, "{}", self.ctx)
        self.assertIsInstance(cm.exception.error, NoMatchingService)

    def test_json_muxer_duplicate_service(self):
        with self.assertRaises(BaboonWiringException) as cm:
            JsonMuxer(
                I1_JsonService(MockI1(BaboonRight), self.rt),
                I1_JsonService(MockI1(BaboonRight), self.rt),
            )
        self.assertIsInstance(cm.exception.error, DuplicateService)

    def test_ueba_muxer_routes_to_i1(self):
        method = BaboonMethodId("I1", "testCall")
        buf = BytesIO()
        I1_In_UEBACodec.instance().encode(self.ctx, LEDataOutputStream(buf), I1_In())
        result = self._ueba_muxer().invoke(method, buf.getvalue(), self.ctx)
        self.assertIsInstance(result, BaboonRight)
        decoded = I1_Out_UEBACodec.instance().decode(self.ctx, LEDataInputStream(BytesIO(result.value)))
        self.assertEqual(decoded.i00, 42)

    def test_ueba_muxer_routes_to_i2(self):
        method = BaboonMethodId("I2", "noErrCall")
        buf = BytesIO()
        I2_In_UEBACodec.instance().encode(self.ctx, LEDataOutputStream(buf), I2_In(value=456))
        result = self._ueba_muxer().invoke(method, buf.getvalue(), self.ctx)
        self.assertIsInstance(result, BaboonRight)
        decoded = I2_Out_UEBACodec.instance().decode(self.ctx, LEDataInputStream(BytesIO(result.value)))
        self.assertEqual(decoded.result, "result_456")

    def test_ueba_muxer_no_matching_service(self):
        method = BaboonMethodId("Nonexistent", "x")
        with self.assertRaises(BaboonWiringException) as cm:
            self._ueba_muxer().invoke(method, b"", self.ctx)
        self.assertIsInstance(cm.exception.error, NoMatchingService)


if __name__ == "__main__":
    unittest.main()
