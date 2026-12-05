import baboon.runtime.shared._
import containers._

class MockI1Outcome extends testpkg.pkg0.I1 {
  def testCall(arg: testpkg.pkg0.i1.testcall.In): Outcome[testpkg.pkg0.i1.testcall.Out] =
    Outcome.Success(testpkg.pkg0.i1.testcall.Out(i00 = 42))

  def testCall2(arg: testpkg.pkg0.T7_Empty): Outcome[testpkg.pkg0.T7_Empty] =
    Outcome.Success(testpkg.pkg0.T7_Empty())
}

class FailingI1Outcome extends testpkg.pkg0.I1 {
  def testCall(arg: testpkg.pkg0.i1.testcall.In): Outcome[testpkg.pkg0.i1.testcall.Out] =
    Outcome.Failure(testpkg.pkg0.i1.testcall.Err(msg = "domain error"))

  def testCall2(arg: testpkg.pkg0.T7_Empty): Outcome[testpkg.pkg0.T7_Empty] =
    Outcome.Failure(testpkg.pkg0.T7_Empty())
}

class ThrowingI1Outcome extends testpkg.pkg0.I1 {
  def testCall(arg: testpkg.pkg0.i1.testcall.In): Outcome[testpkg.pkg0.i1.testcall.Out] =
    throw new RuntimeException("service error")

  def testCall2(arg: testpkg.pkg0.T7_Empty): Outcome[testpkg.pkg0.T7_Empty] =
    throw new RuntimeException("service error")
}

class MockI2Outcome extends testpkg.pkg0.I2 {
  def noErrCall(arg: testpkg.pkg0.i2.noerrcall.In): testpkg.pkg0.i2.noerrcall.Out =
    testpkg.pkg0.i2.noerrcall.Out(result = "result_" + arg.value.toString)
}

class OutcomeWiringTests extends WiringTestsBase {

  type I1     = testpkg.pkg0.I1
  type I2     = testpkg.pkg0.I2
  type Err    = Any
  type Res[A] = Outcome[A]

  val rt: testpkg.pkg0.IBaboonServiceRt = OutcomeServiceRt.instance

  def ok        = "Success"
  def bad       = "Failure"
  def roundTrip = "into Outcome.Success"

  def mockI1     = new MockI1Outcome()
  def failingI1  = new FailingI1Outcome()
  def throwingI1 = new ThrowingI1Outcome()
  def mockI2     = new MockI2Outcome()

  def either[A](res: Res[A]): Either[Err, A] = res match {
    case Outcome.Success(value) => Right(value)
    case Outcome.Failure(error) => Left(error)
  }

  def i1Json(method: BaboonMethodId, data: String, impl: I1): Res[String] =
    testpkg.pkg0.I1Wiring.invokeJson(method, data, impl, rt, ctx)

  def i1Ueba(method: BaboonMethodId, data: Array[Byte], impl: I1): Res[Array[Byte]] =
    testpkg.pkg0.I1Wiring.invokeUeba(method, data, impl, rt, ctx)

  def i2Json(method: BaboonMethodId, data: String, impl: I2): Res[String] =
    testpkg.pkg0.I2Wiring.invokeJson(method, data, impl, rt, ctx)

  def i2Ueba(method: BaboonMethodId, data: Array[Byte], impl: I2): Res[Array[Byte]] =
    testpkg.pkg0.I2Wiring.invokeUeba(method, data, impl, rt, ctx)

  // ==================== Client round-trip (single-param Outcome container) ====================
  // The generated ${Svc}Client decodes the transport response into Outcome[Out]
  // via the same IBaboonServiceRt the server wiring uses. The container is
  // single-parameter (success only), so the wiring error is type-erased into
  // Outcome.Failure(Any).

  private def jsonTransport(impl: testpkg.pkg0.I1): (String, String, String) => String =
    (svc, method, data) =>
      testpkg.pkg0.I1Wiring.invokeJson(BaboonMethodId(svc, method), data, impl, rt, ctx) match {
        case Outcome.Success(wire) => wire
        case Outcome.Failure(err)  => throw new BaboonWiringException(err.asInstanceOf[BaboonWiringError])
      }

  private def uebaTransport(impl: testpkg.pkg0.I1): (String, String, Array[Byte]) => Array[Byte] =
    (svc, method, data) =>
      testpkg.pkg0.I1Wiring.invokeUeba(BaboonMethodId(svc, method), data, impl, rt, ctx) match {
        case Outcome.Success(wire) => wire
        case Outcome.Failure(err)  => throw new BaboonWiringException(err.asInstanceOf[BaboonWiringError])
      }

  private def client(impl: I1) =
    new testpkg.pkg0.I1Client(uebaTransport(impl), jsonTransport(impl), rt, ctx)

  def clientJson(impl: I1): Res[testpkg.pkg0.i1.testcall.Out] =
    client(impl).testCallJson(testpkg.pkg0.i1.testcall.In())

  def clientUeba(impl: I1): Res[testpkg.pkg0.i1.testcall.Out] =
    client(impl).testCall(testpkg.pkg0.i1.testcall.In())
}
