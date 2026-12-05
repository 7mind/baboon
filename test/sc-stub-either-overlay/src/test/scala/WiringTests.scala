import baboon.runtime.shared._

class MockI1Either extends testpkg.pkg0.I1 {
  def testCall(arg: testpkg.pkg0.i1.testcall.In): Either[testpkg.pkg0.i1.testcall.Err, testpkg.pkg0.i1.testcall.Out] =
    Right(testpkg.pkg0.i1.testcall.Out(i00 = 42))

  def testCall2(arg: testpkg.pkg0.T7_Empty): Either[testpkg.pkg0.T7_Empty, testpkg.pkg0.T7_Empty] =
    Right(testpkg.pkg0.T7_Empty())
}

class FailingI1Either extends testpkg.pkg0.I1 {
  def testCall(arg: testpkg.pkg0.i1.testcall.In): Either[testpkg.pkg0.i1.testcall.Err, testpkg.pkg0.i1.testcall.Out] =
    Left(testpkg.pkg0.i1.testcall.Err(msg = "domain error"))

  def testCall2(arg: testpkg.pkg0.T7_Empty): Either[testpkg.pkg0.T7_Empty, testpkg.pkg0.T7_Empty] =
    Left(testpkg.pkg0.T7_Empty())
}

class ThrowingI1Either extends testpkg.pkg0.I1 {
  def testCall(arg: testpkg.pkg0.i1.testcall.In): Either[testpkg.pkg0.i1.testcall.Err, testpkg.pkg0.i1.testcall.Out] =
    throw new RuntimeException("service error")

  def testCall2(arg: testpkg.pkg0.T7_Empty): Either[testpkg.pkg0.T7_Empty, testpkg.pkg0.T7_Empty] =
    throw new RuntimeException("service error")
}

class MockI2Either extends testpkg.pkg0.I2 {
  def noErrCall(arg: testpkg.pkg0.i2.noerrcall.In): testpkg.pkg0.i2.noerrcall.Out =
    testpkg.pkg0.i2.noerrcall.Out(result = "result_" + arg.value.toString)
}

class EitherWiringTests extends WiringTestsBase {

  type I1     = testpkg.pkg0.I1
  type I2     = testpkg.pkg0.I2
  type Err    = BaboonWiringError
  type Res[A] = Either[BaboonWiringError, A]

  val rt: testpkg.pkg0.IBaboonServiceRt = testpkg.pkg0.BaboonServiceRtDefault

  def ok        = "Right"
  def bad       = "Left"
  def roundTrip = "through the server wiring"

  def mockI1     = new MockI1Either()
  def failingI1  = new FailingI1Either()
  def throwingI1 = new ThrowingI1Either()
  def mockI2     = new MockI2Either()

  def either[A](res: Res[A]): Either[Err, A] = res

  def i1Json(method: BaboonMethodId, data: String, impl: I1): Res[String] =
    testpkg.pkg0.I1Wiring.invokeJson(method, data, impl, rt, ctx)

  def i1Ueba(method: BaboonMethodId, data: Array[Byte], impl: I1): Res[Array[Byte]] =
    testpkg.pkg0.I1Wiring.invokeUeba(method, data, impl, rt, ctx)

  def i2Json(method: BaboonMethodId, data: String, impl: I2): Res[String] =
    testpkg.pkg0.I2Wiring.invokeJson(method, data, impl, rt, ctx)

  def i2Ueba(method: BaboonMethodId, data: Array[Byte], impl: I2): Res[Array[Byte]] =
    testpkg.pkg0.I2Wiring.invokeUeba(method, data, impl, rt, ctx)

  // ==================== Cross-domain Muxer ====================
  // A single muxer composes the I1 (errors mode) and I2 (no-err mode)
  // services and routes each call by method.serviceName.

  def newJsonMuxer(): JsonMuxer[Either[BaboonWiringError, String]] =
    new JsonMuxer[Either[BaboonWiringError, String]](
      new testpkg.pkg0.I1JsonService(new MockI1Either(), rt),
      new testpkg.pkg0.I2JsonService(new MockI2Either(), rt),
    )

  def newUebaMuxer(): UebaMuxer[Either[BaboonWiringError, Array[Byte]]] =
    new UebaMuxer[Either[BaboonWiringError, Array[Byte]]](
      new testpkg.pkg0.I1UebaService(new MockI1Either(), rt),
      new testpkg.pkg0.I2UebaService(new MockI2Either(), rt),
    )

  "JsonMuxer" should "route to I1" in {
    val method = BaboonMethodId("I1", "testCall")
    val inputJson = testpkg.pkg0.i1.testcall.In_JsonCodec.instance
      .encode(ctx, testpkg.pkg0.i1.testcall.In()).noSpaces

    newJsonMuxer().invoke(method, inputJson, ctx) match {
      case Right(jsonStr) =>
        val wire = io.circe.parser.parse(jsonStr).fold(throw _, identity)
        val decoded = testpkg.pkg0.i1.testcall.Out_JsonCodec.instance
          .decode(ctx, wire).fold(ex => fail(ex.toString), identity)
        decoded.i00 shouldBe 42
      case Left(err) => fail(s"Expected Right, got Left($err)")
    }
  }

  "JsonMuxer" should "route to I2" in {
    val method = BaboonMethodId("I2", "noErrCall")
    val inputJson = testpkg.pkg0.i2.noerrcall.In_JsonCodec.instance
      .encode(ctx, testpkg.pkg0.i2.noerrcall.In(value = 123)).noSpaces

    newJsonMuxer().invoke(method, inputJson, ctx) match {
      case Right(jsonStr) =>
        val wire = io.circe.parser.parse(jsonStr).fold(throw _, identity)
        val decoded = testpkg.pkg0.i2.noerrcall.Out_JsonCodec.instance
          .decode(ctx, wire).fold(ex => fail(ex.toString), identity)
        decoded.result shouldBe "result_123"
      case Left(err) => fail(s"Expected Right, got Left($err)")
    }
  }

  "JsonMuxer" should "throw NoMatchingService for an unregistered service" in {
    val method = BaboonMethodId("Nonexistent", "x")
    val ex = intercept[BaboonWiringException](newJsonMuxer().invoke(method, "{}", ctx))
    ex.error shouldBe a[BaboonWiringError.NoMatchingService]
  }

  "JsonMuxer" should "throw DuplicateService on duplicate registration" in {
    val ex = intercept[BaboonWiringException](
      new JsonMuxer[Either[BaboonWiringError, String]](
        new testpkg.pkg0.I1JsonService(new MockI1Either(), rt),
        new testpkg.pkg0.I1JsonService(new MockI1Either(), rt),
      )
    )
    ex.error shouldBe a[BaboonWiringError.DuplicateService]
  }

  "UebaMuxer" should "route to I1" in {
    val method = BaboonMethodId("I1", "testCall")
    val oms = new java.io.ByteArrayOutputStream()
    val bw  = new baboon.runtime.shared.LEDataOutputStream(oms)
    testpkg.pkg0.i1.testcall.In_UEBACodec.instance.encode(ctx, bw, testpkg.pkg0.i1.testcall.In())
    bw.flush()

    newUebaMuxer().invoke(method, oms.toByteArray, ctx) match {
      case Right(outputBytes) =>
        val br = new baboon.runtime.shared.LEDataInputStream(new java.io.ByteArrayInputStream(outputBytes))
        val decoded = testpkg.pkg0.i1.testcall.Out_UEBACodec.instance
          .decode(ctx, br).fold(ex => fail(ex.toString), identity)
        decoded.i00 shouldBe 42
      case Left(err) => fail(s"Expected Right, got Left($err)")
    }
  }

  "UebaMuxer" should "route to I2" in {
    val method = BaboonMethodId("I2", "noErrCall")
    val oms = new java.io.ByteArrayOutputStream()
    val bw  = new baboon.runtime.shared.LEDataOutputStream(oms)
    testpkg.pkg0.i2.noerrcall.In_UEBACodec.instance.encode(ctx, bw, testpkg.pkg0.i2.noerrcall.In(value = 456))
    bw.flush()

    newUebaMuxer().invoke(method, oms.toByteArray, ctx) match {
      case Right(outputBytes) =>
        val br = new baboon.runtime.shared.LEDataInputStream(new java.io.ByteArrayInputStream(outputBytes))
        val decoded = testpkg.pkg0.i2.noerrcall.Out_UEBACodec.instance
          .decode(ctx, br).fold(ex => fail(ex.toString), identity)
        decoded.result shouldBe "result_456"
      case Left(err) => fail(s"Expected Right, got Left($err)")
    }
  }

  "UebaMuxer" should "throw NoMatchingService for an unregistered service" in {
    val method = BaboonMethodId("Nonexistent", "x")
    val ex = intercept[BaboonWiringException](newUebaMuxer().invoke(method, Array.emptyByteArray, ctx))
    ex.error shouldBe a[BaboonWiringError.NoMatchingService]
  }

  // ==================== Client round-trip ====================
  // The generated ${Svc}Client encodes the request, hands it to a transport
  // callback, and decodes the response into the same result container the
  // server wiring uses (here: Either[BaboonWiringError, Out]). The in-process
  // transport routes straight into ${Svc}Wiring.invoke{Json,Ueba} and returns
  // the success wire, exercising the result-container path end-to-end.

  private def jsonTransport(impl: testpkg.pkg0.I1): (String, String, String) => String =
    (svc, method, data) =>
      testpkg.pkg0.I1Wiring.invokeJson(BaboonMethodId(svc, method), data, impl, rt, ctx) match {
        case Right(wire) => wire
        case Left(err)   => throw new BaboonWiringException(err)
      }

  private def uebaTransport(impl: testpkg.pkg0.I1): (String, String, Array[Byte]) => Array[Byte] =
    (svc, method, data) =>
      testpkg.pkg0.I1Wiring.invokeUeba(BaboonMethodId(svc, method), data, impl, rt, ctx) match {
        case Right(wire) => wire
        case Left(err)   => throw new BaboonWiringException(err)
      }

  private def client(impl: I1) =
    new testpkg.pkg0.I1Client(uebaTransport(impl), jsonTransport(impl), rt, ctx)

  def clientJson(impl: I1): Res[testpkg.pkg0.i1.testcall.Out] =
    client(impl).testCallJson(testpkg.pkg0.i1.testcall.In())

  def clientUeba(impl: I1): Res[testpkg.pkg0.i1.testcall.Out] =
    client(impl).testCall(testpkg.pkg0.i1.testcall.In())

  "I1Client" should "surface a DecoderFailed when the transport returns garbage" in {
    val impl   = new MockI1Either()
    val badTransport: (String, String, String) => String = (_, _, _) => "not valid json!!"
    val client = new testpkg.pkg0.I1Client(uebaTransport(impl), badTransport, rt, ctx)

    client.testCallJson(testpkg.pkg0.i1.testcall.In()) match {
      case Left(err) => err shouldBe a[BaboonWiringError.DecoderFailed]
      case Right(_)  => fail("Expected Left(DecoderFailed)")
    }
  }

  "I2Client.noErrCallJson" should "round-trip through the server wiring" in {
    val impl = new MockI2Either()
    val jsonT: (String, String, String) => String =
      (svc, method, data) =>
        testpkg.pkg0.I2Wiring.invokeJson(BaboonMethodId(svc, method), data, impl, rt, ctx) match {
          case Right(wire) => wire
          case Left(err)   => throw new BaboonWiringException(err)
        }
    val uebaT: (String, String, Array[Byte]) => Array[Byte] =
      (svc, method, data) =>
        testpkg.pkg0.I2Wiring.invokeUeba(BaboonMethodId(svc, method), data, impl, rt, ctx) match {
          case Right(wire) => wire
          case Left(err)   => throw new BaboonWiringException(err)
        }
    val client = new testpkg.pkg0.I2Client(uebaT, jsonT, rt, ctx)

    client.noErrCallJson(testpkg.pkg0.i2.noerrcall.In(value = 7)) match {
      case Right(out) => out.result shouldBe "result_7"
      case Left(err)  => fail(s"Expected Right, got Left($err)")
    }
  }
}
