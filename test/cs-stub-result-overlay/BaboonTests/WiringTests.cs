#nullable enable

using System;
using Baboon.Runtime.Shared;
using CustomContainers;
using NUnit.Framework;

namespace ConversionsTest
{
    // Service method return types with Result<$success, $error>:
    //   I1.testCall returns Result<Out, Err>
    //   I1.testCall2 returns Result<T7_Empty, T7_Empty>
    //   I2.noErrCall returns plain Out (no err type)

    public class MockI1Result : Testpkg.Pkg0.II1
    {
        public Result<Testpkg.Pkg0.I1.TestCall.Out, Testpkg.Pkg0.I1.TestCall.Err> TestCall(
            Testpkg.Pkg0.I1.TestCall.In arg)
        {
            return new Result<Testpkg.Pkg0.I1.TestCall.Out, Testpkg.Pkg0.I1.TestCall.Err>.Success(
                new Testpkg.Pkg0.I1.TestCall.Out(42));
        }

        public Result<Testpkg.Pkg0.T7_Empty, Testpkg.Pkg0.T7_Empty> TestCall2(
            Testpkg.Pkg0.T7_Empty arg)
        {
            return new Result<Testpkg.Pkg0.T7_Empty, Testpkg.Pkg0.T7_Empty>.Success(
                new Testpkg.Pkg0.T7_Empty());
        }
    }

    public class FailingI1Result : Testpkg.Pkg0.II1
    {
        public Result<Testpkg.Pkg0.I1.TestCall.Out, Testpkg.Pkg0.I1.TestCall.Err> TestCall(
            Testpkg.Pkg0.I1.TestCall.In arg)
        {
            return new Result<Testpkg.Pkg0.I1.TestCall.Out, Testpkg.Pkg0.I1.TestCall.Err>.Failure(
                new Testpkg.Pkg0.I1.TestCall.Err("domain error"));
        }

        public Result<Testpkg.Pkg0.T7_Empty, Testpkg.Pkg0.T7_Empty> TestCall2(
            Testpkg.Pkg0.T7_Empty arg)
        {
            return new Result<Testpkg.Pkg0.T7_Empty, Testpkg.Pkg0.T7_Empty>.Failure(
                new Testpkg.Pkg0.T7_Empty());
        }
    }

    public class ThrowingI1Result : Testpkg.Pkg0.II1
    {
        public Result<Testpkg.Pkg0.I1.TestCall.Out, Testpkg.Pkg0.I1.TestCall.Err> TestCall(
            Testpkg.Pkg0.I1.TestCall.In arg)
        {
            throw new InvalidOperationException("service error");
        }

        public Result<Testpkg.Pkg0.T7_Empty, Testpkg.Pkg0.T7_Empty> TestCall2(
            Testpkg.Pkg0.T7_Empty arg)
        {
            throw new InvalidOperationException("service error");
        }
    }

    public class MockI2Result : Testpkg.Pkg0.II2
    {
        public Testpkg.Pkg0.I2.NoErrCall.Out NoErrCall(Testpkg.Pkg0.I2.NoErrCall.In arg)
        {
            return new Testpkg.Pkg0.I2.NoErrCall.Out("result_" + arg.Value);
        }
    }

    [TestFixture]
    public class ResultWiringTests : WiringTestsBase<
        Result<string, BaboonWiringError>,
        Result<string, BaboonWiringError>.Success,
        Result<string, BaboonWiringError>.Failure,
        Result<byte[], BaboonWiringError>,
        Result<byte[], BaboonWiringError>.Success,
        Result<byte[], BaboonWiringError>.Failure>
    {
        private readonly ResultServiceRt _rt = ResultServiceRt.Instance;

        // Wiring return type: Result<string, BaboonWiringError> for JSON
        //                     Result<byte[], BaboonWiringError> for UEBA

        private static Testpkg.Pkg0.II1 NewI1(I1Kind kind) => kind switch
        {
            I1Kind.Mock => new MockI1Result(),
            I1Kind.Failing => new FailingI1Result(),
            I1Kind.Throwing => new ThrowingI1Result(),
            _ => throw new ArgumentOutOfRangeException(nameof(kind)),
        };

        protected override Result<string, BaboonWiringError> InvokeI1Json(
            I1Kind kind, BaboonMethodId method, string input) =>
            Testpkg.Pkg0.I1Wiring.InvokeJson(method, input, NewI1(kind), _rt, Ctx);

        protected override Result<byte[], BaboonWiringError> InvokeI1Ueba(
            I1Kind kind, BaboonMethodId method, byte[] input) =>
            Testpkg.Pkg0.I1Wiring.InvokeUeba(method, input, NewI1(kind), _rt, Ctx);

        protected override Result<string, BaboonWiringError> InvokeI2Json(
            BaboonMethodId method, string input) =>
            Testpkg.Pkg0.I2Wiring.InvokeJson(method, input, new MockI2Result(), _rt, Ctx);

        protected override Result<byte[], BaboonWiringError> InvokeI2Ueba(
            BaboonMethodId method, byte[] input) =>
            Testpkg.Pkg0.I2Wiring.InvokeUeba(method, input, new MockI2Result(), _rt, Ctx);

        protected override string JsonValue(Result<string, BaboonWiringError>.Success ok) => ok.Value;
        protected override object JsonError(Result<string, BaboonWiringError>.Failure err) => err.Value;
        protected override byte[] UebaValue(Result<byte[], BaboonWiringError>.Success ok) => ok.Value;
        protected override object UebaError(Result<byte[], BaboonWiringError>.Failure err) => err.Value;
    }
}
