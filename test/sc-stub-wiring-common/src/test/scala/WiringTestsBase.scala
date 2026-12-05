import baboon.runtime.shared._
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

// The dispatcher and client round-trip cases every Scala wiring lane runs
// (test-sc-wiring-{either,result,outcome,hkt}). A lane supplies its service
// implementations, the generated wiring and client calls with their native
// result container, and `either`, which matches the native constructors.
abstract class WiringTestsBase extends AnyFlatSpec with Matchers {

  type I1
  type I2
  type Err
  type Res[A]

  // Read while the cases register, so a lane must define these as `def`.
  def ok: String
  def bad: String
  def roundTrip: String

  def mockI1: I1
  def failingI1: I1
  def throwingI1: I1
  def mockI2: I2

  def either[A](res: Res[A]): Either[Err, A]

  def i1Json(method: BaboonMethodId, data: String, impl: I1): Res[String]
  def i1Ueba(method: BaboonMethodId, data: Array[Byte], impl: I1): Res[Array[Byte]]
  def i2Json(method: BaboonMethodId, data: String, impl: I2): Res[String]
  def i2Ueba(method: BaboonMethodId, data: Array[Byte], impl: I2): Res[Array[Byte]]

  def clientJson(impl: I1): Res[testpkg.pkg0.i1.testcall.Out]
  def clientUeba(impl: I1): Res[testpkg.pkg0.i1.testcall.Out]

  val ctx: BaboonCodecContext = BaboonCodecContext.Default

  // ==================== I1 JSON Tests ====================

  "I1Wiring.invokeJson testCall" should s"return $ok for success" in {
    val impl   = mockI1
    val method = BaboonMethodId("I1", "testCall")
    val inputJson = testpkg.pkg0.i1.testcall.In_JsonCodec.instance
      .encode(ctx, testpkg.pkg0.i1.testcall.In()).noSpaces

    val result = i1Json(method, inputJson, impl)

    either(result) match {
      case Right(jsonStr) =>
        val wire = io.circe.parser.parse(jsonStr).fold(throw _, identity)
        val decoded = testpkg.pkg0.i1.testcall.Out_JsonCodec.instance
          .decode(ctx, wire)
          .fold(ex => fail(ex.toString), identity)
        decoded.i00 shouldBe 42
      case Left(err) => fail(s"Expected $ok, got $bad($err)")
    }
  }

  "I1Wiring.invokeJson testCall2" should s"return $ok for success" in {
    val impl   = mockI1
    val method = BaboonMethodId("I1", "testCall2")
    val inputJson = testpkg.pkg0.T7_Empty_JsonCodec.instance
      .encode(ctx, testpkg.pkg0.T7_Empty()).noSpaces

    val result = i1Json(method, inputJson, impl)

    either(result) shouldBe a[Right[_, _]]
  }

  "I1Wiring.invokeJson" should s"return $bad(CallFailed) for domain error" in {
    val impl   = failingI1
    val method = BaboonMethodId("I1", "testCall")
    val inputJson = testpkg.pkg0.i1.testcall.In_JsonCodec.instance
      .encode(ctx, testpkg.pkg0.i1.testcall.In()).noSpaces

    val result = i1Json(method, inputJson, impl)

    either(result) match {
      case Left(err) => err shouldBe a[BaboonWiringError.CallFailed]
      case Right(_)  => fail(s"Expected $bad(CallFailed)")
    }
  }

  "I1Wiring.invokeJson" should s"return $bad(NoMatchingMethod) for unknown method" in {
    val impl   = mockI1
    val method = BaboonMethodId("I1", "nonexistent")

    val result = i1Json(method, "{}", impl)

    either(result) match {
      case Left(err) => err shouldBe a[BaboonWiringError.NoMatchingMethod]
      case Right(_)  => fail(s"Expected $bad(NoMatchingMethod)")
    }
  }

  "I1Wiring.invokeJson" should s"return $bad(DecoderFailed) for bad input" in {
    val impl   = mockI1
    val method = BaboonMethodId("I1", "testCall")

    val result = i1Json(method, "not valid json!!", impl)

    either(result) match {
      case Left(err) => err shouldBe a[BaboonWiringError.DecoderFailed]
      case Right(_)  => fail(s"Expected $bad(DecoderFailed)")
    }
  }

  "I1Wiring.invokeJson" should s"return $bad(CallFailed) when service throws" in {
    val impl   = throwingI1
    val method = BaboonMethodId("I1", "testCall")
    val inputJson = testpkg.pkg0.i1.testcall.In_JsonCodec.instance
      .encode(ctx, testpkg.pkg0.i1.testcall.In()).noSpaces

    val result = i1Json(method, inputJson, impl)

    either(result) match {
      case Left(err) => err shouldBe a[BaboonWiringError.CallFailed]
      case Right(_)  => fail(s"Expected $bad(CallFailed)")
    }
  }

  // ==================== I1 UEBA Tests ====================

  "I1Wiring.invokeUeba testCall" should s"return $ok for success" in {
    val impl   = mockI1
    val method = BaboonMethodId("I1", "testCall")

    val oms = new java.io.ByteArrayOutputStream()
    val bw  = new baboon.runtime.shared.LEDataOutputStream(oms)
    testpkg.pkg0.i1.testcall.In_UEBACodec.instance.encode(ctx, bw, testpkg.pkg0.i1.testcall.In())
    bw.flush()
    val inputBytes = oms.toByteArray

    val result = i1Ueba(method, inputBytes, impl)

    either(result) match {
      case Right(outputBytes) =>
        val ims = new java.io.ByteArrayInputStream(outputBytes)
        val br  = new baboon.runtime.shared.LEDataInputStream(ims)
        val decoded = testpkg.pkg0.i1.testcall.Out_UEBACodec.instance
          .decode(ctx, br)
          .fold(ex => fail(ex.toString), identity)
        decoded.i00 shouldBe 42
      case Left(err) => fail(s"Expected $ok, got $bad($err)")
    }
  }

  "I1Wiring.invokeUeba" should s"return $bad(NoMatchingMethod) for unknown method" in {
    val impl   = mockI1
    val method = BaboonMethodId("I1", "nonexistent")

    val result = i1Ueba(method, Array.emptyByteArray, impl)

    either(result) match {
      case Left(err) => err shouldBe a[BaboonWiringError.NoMatchingMethod]
      case Right(_)  => fail(s"Expected $bad(NoMatchingMethod)")
    }
  }

  "I1Wiring.invokeUeba" should s"return $bad(CallFailed) when service throws" in {
    val impl   = throwingI1
    val method = BaboonMethodId("I1", "testCall")

    val oms = new java.io.ByteArrayOutputStream()
    val bw  = new baboon.runtime.shared.LEDataOutputStream(oms)
    testpkg.pkg0.i1.testcall.In_UEBACodec.instance.encode(ctx, bw, testpkg.pkg0.i1.testcall.In())
    bw.flush()
    val inputBytes = oms.toByteArray

    val result = i1Ueba(method, inputBytes, impl)

    either(result) match {
      case Left(err) => err shouldBe a[BaboonWiringError.CallFailed]
      case Right(_)  => fail(s"Expected $bad(CallFailed)")
    }
  }

  // ==================== I2 Tests (no err type) ====================

  "I2Wiring.invokeJson noErrCall" should s"return $ok for success" in {
    val impl   = mockI2
    val method = BaboonMethodId("I2", "noErrCall")
    val inputJson = testpkg.pkg0.i2.noerrcall.In_JsonCodec.instance
      .encode(ctx, testpkg.pkg0.i2.noerrcall.In(value = 123)).noSpaces

    val result = i2Json(method, inputJson, impl)

    either(result) match {
      case Right(jsonStr) =>
        val wire = io.circe.parser.parse(jsonStr).fold(throw _, identity)
        val decoded = testpkg.pkg0.i2.noerrcall.Out_JsonCodec.instance
          .decode(ctx, wire)
          .fold(ex => fail(ex.toString), identity)
        decoded.result shouldBe "result_123"
      case Left(err) => fail(s"Expected $ok, got $bad($err)")
    }
  }

  "I2Wiring.invokeUeba noErrCall" should s"return $ok for success" in {
    val impl   = mockI2
    val method = BaboonMethodId("I2", "noErrCall")

    val oms = new java.io.ByteArrayOutputStream()
    val bw  = new baboon.runtime.shared.LEDataOutputStream(oms)
    testpkg.pkg0.i2.noerrcall.In_UEBACodec.instance.encode(ctx, bw, testpkg.pkg0.i2.noerrcall.In(value = 456))
    bw.flush()
    val inputBytes = oms.toByteArray

    val result = i2Ueba(method, inputBytes, impl)

    either(result) match {
      case Right(outputBytes) =>
        val ims = new java.io.ByteArrayInputStream(outputBytes)
        val br  = new baboon.runtime.shared.LEDataInputStream(ims)
        val decoded = testpkg.pkg0.i2.noerrcall.Out_UEBACodec.instance
          .decode(ctx, br)
          .fold(ex => fail(ex.toString), identity)
        decoded.result shouldBe "result_456"
      case Left(err) => fail(s"Expected $ok, got $bad($err)")
    }
  }

  // ==================== Client round-trip ====================

  "I1Client.testCallJson" should s"round-trip $roundTrip" in {
    val impl = mockI1

    either(clientJson(impl)) match {
      case Right(out) => out.i00 shouldBe 42
      case Left(err)  => fail(s"Expected $ok, got $bad($err)")
    }
  }

  "I1Client.testCall (UEBA)" should s"round-trip $roundTrip" in {
    val impl = mockI1

    either(clientUeba(impl)) match {
      case Right(out) => out.i00 shouldBe 42
      case Left(err)  => fail(s"Expected $ok, got $bad($err)")
    }
  }
}
