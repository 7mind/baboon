#nullable enable

using System;
using Baboon.Runtime.Shared;
using CustomContainers;
using NUnit.Framework;

namespace ConversionsTest
{
    // Service method return types with Outcome<$success>:
    //   I1.testCall returns Outcome<Out> (err type is phantom)
    //   I1.testCall2 returns Outcome<T7_Empty>
    //   I2.noErrCall returns plain Out (no err type)

    public class MockI1Outcome : Testpkg.Pkg0.II1
    {
        public Outcome<Testpkg.Pkg0.I1.TestCall.Out> TestCall(
            Testpkg.Pkg0.I1.TestCall.In arg)
        {
            return new Outcome<Testpkg.Pkg0.I1.TestCall.Out>.Success(
                new Testpkg.Pkg0.I1.TestCall.Out(42));
        }

        public Outcome<Testpkg.Pkg0.T7_Empty> TestCall2(
            Testpkg.Pkg0.T7_Empty arg)
        {
            return new Outcome<Testpkg.Pkg0.T7_Empty>.Success(
                new Testpkg.Pkg0.T7_Empty());
        }
    }

    public class FailingI1Outcome : Testpkg.Pkg0.II1
    {
        public Outcome<Testpkg.Pkg0.I1.TestCall.Out> TestCall(
            Testpkg.Pkg0.I1.TestCall.In arg)
        {
            return new Outcome<Testpkg.Pkg0.I1.TestCall.Out>.Failure(
                new Testpkg.Pkg0.I1.TestCall.Err("domain error"));
        }

        public Outcome<Testpkg.Pkg0.T7_Empty> TestCall2(
            Testpkg.Pkg0.T7_Empty arg)
        {
            return new Outcome<Testpkg.Pkg0.T7_Empty>.Failure(
                new Testpkg.Pkg0.T7_Empty());
        }
    }

    public class ThrowingI1Outcome : Testpkg.Pkg0.II1
    {
        public Outcome<Testpkg.Pkg0.I1.TestCall.Out> TestCall(
            Testpkg.Pkg0.I1.TestCall.In arg)
        {
            throw new InvalidOperationException("service error");
        }

        public Outcome<Testpkg.Pkg0.T7_Empty> TestCall2(
            Testpkg.Pkg0.T7_Empty arg)
        {
            throw new InvalidOperationException("service error");
        }
    }

    public class MockI2Outcome : Testpkg.Pkg0.II2
    {
        public Testpkg.Pkg0.I2.NoErrCall.Out NoErrCall(Testpkg.Pkg0.I2.NoErrCall.In arg)
        {
            return new Testpkg.Pkg0.I2.NoErrCall.Out("result_" + arg.Value);
        }
    }

    [TestFixture]
    public class OutcomeWiringTests : WiringTestsBase<
        Outcome<string>, Outcome<string>.Success, Outcome<string>.Failure,
        Outcome<byte[]>, Outcome<byte[]>.Success, Outcome<byte[]>.Failure>
    {
        private readonly OutcomeServiceRt _rt = OutcomeServiceRt.Instance;

        // Wiring return type: Outcome<string> for JSON, Outcome<byte[]> for UEBA
        // Errors are tracked as object inside Outcome.Failure

        private static Testpkg.Pkg0.II1 NewI1(I1Kind kind) => kind switch
        {
            I1Kind.Mock => new MockI1Outcome(),
            I1Kind.Failing => new FailingI1Outcome(),
            I1Kind.Throwing => new ThrowingI1Outcome(),
            _ => throw new ArgumentOutOfRangeException(nameof(kind)),
        };

        protected override Outcome<string> InvokeI1Json(
            I1Kind kind, BaboonMethodId method, string input) =>
            Testpkg.Pkg0.I1Wiring.InvokeJson(method, input, NewI1(kind), _rt, Ctx);

        protected override Outcome<byte[]> InvokeI1Ueba(
            I1Kind kind, BaboonMethodId method, byte[] input) =>
            Testpkg.Pkg0.I1Wiring.InvokeUeba(method, input, NewI1(kind), _rt, Ctx);

        protected override Outcome<string> InvokeI2Json(
            BaboonMethodId method, string input) =>
            Testpkg.Pkg0.I2Wiring.InvokeJson(method, input, new MockI2Outcome(), _rt, Ctx);

        protected override Outcome<byte[]> InvokeI2Ueba(
            BaboonMethodId method, byte[] input) =>
            Testpkg.Pkg0.I2Wiring.InvokeUeba(method, input, new MockI2Outcome(), _rt, Ctx);

        protected override string JsonValue(Outcome<string>.Success ok) => ok.Value;
        protected override object JsonError(Outcome<string>.Failure err) => err.Error;
        protected override byte[] UebaValue(Outcome<byte[]>.Success ok) => ok.Value;
        protected override object UebaError(Outcome<byte[]>.Failure err) => err.Error;
    }
}
