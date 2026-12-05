import baboon.runtime.shared._
import custom._

class MockI1Hkt extends testpkg.pkg0.I1[MyBi] {
  def testCall(arg: testpkg.pkg0.i1.testcall.In): MyBi[testpkg.pkg0.i1.testcall.Err, testpkg.pkg0.i1.testcall.Out] =
    MyBi.Good(testpkg.pkg0.i1.testcall.Out(i00 = 42))

  def testCall2(arg: testpkg.pkg0.T7_Empty): MyBi[testpkg.pkg0.T7_Empty, testpkg.pkg0.T7_Empty] =
    MyBi.Good(testpkg.pkg0.T7_Empty())
}

class FailingI1Hkt extends testpkg.pkg0.I1[MyBi] {
  def testCall(arg: testpkg.pkg0.i1.testcall.In): MyBi[testpkg.pkg0.i1.testcall.Err, testpkg.pkg0.i1.testcall.Out] =
    MyBi.Bad(testpkg.pkg0.i1.testcall.Err(msg = "domain error"))

  def testCall2(arg: testpkg.pkg0.T7_Empty): MyBi[testpkg.pkg0.T7_Empty, testpkg.pkg0.T7_Empty] =
    MyBi.Bad(testpkg.pkg0.T7_Empty())
}

class ThrowingI1Hkt extends testpkg.pkg0.I1[MyBi] {
  def testCall(arg: testpkg.pkg0.i1.testcall.In): MyBi[testpkg.pkg0.i1.testcall.Err, testpkg.pkg0.i1.testcall.Out] =
    throw new RuntimeException("service error")

  def testCall2(arg: testpkg.pkg0.T7_Empty): MyBi[testpkg.pkg0.T7_Empty, testpkg.pkg0.T7_Empty] =
    throw new RuntimeException("service error")
}

class MockI2Hkt extends testpkg.pkg0.I2[MyBi] {
  def noErrCall(arg: testpkg.pkg0.i2.noerrcall.In): testpkg.pkg0.i2.noerrcall.Out =
    testpkg.pkg0.i2.noerrcall.Out(result = "result_" + arg.value.toString)
}

class HktWiringTests extends WiringTestsBase {

  type I1     = testpkg.pkg0.I1[MyBi]
  type I2     = testpkg.pkg0.I2[MyBi]
  type Err    = BaboonWiringError
  type Res[A] = MyBi[BaboonWiringError, A]

  val rt: testpkg.pkg0.IBaboonServiceRt[MyBi] = MyBiServiceRt.instance

  def ok        = "Good"
  def bad       = "Bad"
  def roundTrip = "into MyBi.Good"

  def mockI1     = new MockI1Hkt()
  def failingI1  = new FailingI1Hkt()
  def throwingI1 = new ThrowingI1Hkt()
  def mockI2     = new MockI2Hkt()

  def either[A](res: Res[A]): Either[Err, A] = res match {
    case MyBi.Good(value) => Right(value)
    case MyBi.Bad(error)  => Left(error)
  }

  def i1Json(method: BaboonMethodId, data: String, impl: I1): Res[String] =
    testpkg.pkg0.I1Wiring.invokeJson(method, data, impl, rt, ctx)

  def i1Ueba(method: BaboonMethodId, data: Array[Byte], impl: I1): Res[Array[Byte]] =
    testpkg.pkg0.I1Wiring.invokeUeba(method, data, impl, rt, ctx)

  def i2Json(method: BaboonMethodId, data: String, impl: I2): Res[String] =
    testpkg.pkg0.I2Wiring.invokeJson(method, data, impl, rt, ctx)

  def i2Ueba(method: BaboonMethodId, data: Array[Byte], impl: I2): Res[Array[Byte]] =
    testpkg.pkg0.I2Wiring.invokeUeba(method, data, impl, rt, ctx)

  // ==================== Client round-trip (HKT result container) ====================
  // The generated ${Svc}Client is generic over the user's HKT F and decodes
  // the transport response into F[BaboonWiringError, Out] via the same
  // IBaboonServiceRt the server wiring uses. The in-process transport routes
  // into ${Svc}Wiring and unwraps the MyBi.Good success wire.

  private def jsonTransport(impl: testpkg.pkg0.I1[MyBi]): (String, String, String) => String =
    (svc, method, data) =>
      testpkg.pkg0.I1Wiring.invokeJson(BaboonMethodId(svc, method), data, impl, rt, ctx) match {
        case MyBi.Good(wire) => wire
        case MyBi.Bad(err)   => throw new BaboonWiringException(err.asInstanceOf[BaboonWiringError])
      }

  private def uebaTransport(impl: testpkg.pkg0.I1[MyBi]): (String, String, Array[Byte]) => Array[Byte] =
    (svc, method, data) =>
      testpkg.pkg0.I1Wiring.invokeUeba(BaboonMethodId(svc, method), data, impl, rt, ctx) match {
        case MyBi.Good(wire) => wire
        case MyBi.Bad(err)   => throw new BaboonWiringException(err.asInstanceOf[BaboonWiringError])
      }

  private def client(impl: I1) =
    new testpkg.pkg0.I1Client[MyBi](uebaTransport(impl), jsonTransport(impl), rt, ctx)

  def clientJson(impl: I1): Res[testpkg.pkg0.i1.testcall.Out] =
    client(impl).testCallJson(testpkg.pkg0.i1.testcall.In())

  def clientUeba(impl: I1): Res[testpkg.pkg0.i1.testcall.Out] =
    client(impl).testCall(testpkg.pkg0.i1.testcall.In())

  "I1Client" should "surface a DecoderFailed (MyBi.Bad) when the transport returns garbage" in {
    val impl   = new MockI1Hkt()
    val badTransport: (String, String, String) => String = (_, _, _) => "not valid json!!"
    val client = new testpkg.pkg0.I1Client[MyBi](uebaTransport(impl), badTransport, rt, ctx)

    client.testCallJson(testpkg.pkg0.i1.testcall.In()) match {
      case MyBi.Bad(err) => err shouldBe a[BaboonWiringError.DecoderFailed]
      case MyBi.Good(_)  => fail("Expected Bad(DecoderFailed)")
    }
  }
}
