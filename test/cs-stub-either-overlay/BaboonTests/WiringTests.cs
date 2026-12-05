#nullable enable

using System;
using System.IO;
using Baboon.Runtime.Shared;
using Newtonsoft.Json.Linq;
using NUnit.Framework;

namespace ConversionsTest
{
    public class MockI1Either : Testpkg.Pkg0.II1
    {
        public Either<Testpkg.Pkg0.I1.TestCall.Err, Testpkg.Pkg0.I1.TestCall.Out> TestCall(
            Testpkg.Pkg0.I1.TestCall.In arg)
        {
            return new Either<Testpkg.Pkg0.I1.TestCall.Err, Testpkg.Pkg0.I1.TestCall.Out>.Right(
                new Testpkg.Pkg0.I1.TestCall.Out(42));
        }

        public Either<Testpkg.Pkg0.T7_Empty, Testpkg.Pkg0.T7_Empty> TestCall2(
            Testpkg.Pkg0.T7_Empty arg)
        {
            return new Either<Testpkg.Pkg0.T7_Empty, Testpkg.Pkg0.T7_Empty>.Right(
                new Testpkg.Pkg0.T7_Empty());
        }
    }

    public class FailingI1Either : Testpkg.Pkg0.II1
    {
        public Either<Testpkg.Pkg0.I1.TestCall.Err, Testpkg.Pkg0.I1.TestCall.Out> TestCall(
            Testpkg.Pkg0.I1.TestCall.In arg)
        {
            return new Either<Testpkg.Pkg0.I1.TestCall.Err, Testpkg.Pkg0.I1.TestCall.Out>.Left(
                new Testpkg.Pkg0.I1.TestCall.Err("domain error"));
        }

        public Either<Testpkg.Pkg0.T7_Empty, Testpkg.Pkg0.T7_Empty> TestCall2(
            Testpkg.Pkg0.T7_Empty arg)
        {
            return new Either<Testpkg.Pkg0.T7_Empty, Testpkg.Pkg0.T7_Empty>.Left(
                new Testpkg.Pkg0.T7_Empty());
        }
    }

    public class ThrowingI1Either : Testpkg.Pkg0.II1
    {
        public Either<Testpkg.Pkg0.I1.TestCall.Err, Testpkg.Pkg0.I1.TestCall.Out> TestCall(
            Testpkg.Pkg0.I1.TestCall.In arg)
        {
            throw new InvalidOperationException("service error");
        }

        public Either<Testpkg.Pkg0.T7_Empty, Testpkg.Pkg0.T7_Empty> TestCall2(
            Testpkg.Pkg0.T7_Empty arg)
        {
            throw new InvalidOperationException("service error");
        }
    }

    public class MockI2Either : Testpkg.Pkg0.II2
    {
        public Testpkg.Pkg0.I2.NoErrCall.Out NoErrCall(Testpkg.Pkg0.I2.NoErrCall.In arg)
        {
            return new Testpkg.Pkg0.I2.NoErrCall.Out("result_" + arg.Value);
        }
    }

    [TestFixture]
    public class EitherWiringTests : WiringTestsBase<
        Either<BaboonWiringError, string>,
        Either<BaboonWiringError, string>.Right,
        Either<BaboonWiringError, string>.Left,
        Either<BaboonWiringError, byte[]>,
        Either<BaboonWiringError, byte[]>.Right,
        Either<BaboonWiringError, byte[]>.Left>
    {
        private readonly Testpkg.Pkg0.BaboonServiceRtDefault _rt =
            Testpkg.Pkg0.BaboonServiceRtDefault.Instance;

        private static Testpkg.Pkg0.II1 NewI1(I1Kind kind) => kind switch
        {
            I1Kind.Mock => new MockI1Either(),
            I1Kind.Failing => new FailingI1Either(),
            I1Kind.Throwing => new ThrowingI1Either(),
            _ => throw new ArgumentOutOfRangeException(nameof(kind)),
        };

        protected override Either<BaboonWiringError, string> InvokeI1Json(
            I1Kind kind, BaboonMethodId method, string input) =>
            Testpkg.Pkg0.I1Wiring.InvokeJson(method, input, NewI1(kind), _rt, Ctx);

        protected override Either<BaboonWiringError, byte[]> InvokeI1Ueba(
            I1Kind kind, BaboonMethodId method, byte[] input) =>
            Testpkg.Pkg0.I1Wiring.InvokeUeba(method, input, NewI1(kind), _rt, Ctx);

        protected override Either<BaboonWiringError, string> InvokeI2Json(
            BaboonMethodId method, string input) =>
            Testpkg.Pkg0.I2Wiring.InvokeJson(method, input, new MockI2Either(), _rt, Ctx);

        protected override Either<BaboonWiringError, byte[]> InvokeI2Ueba(
            BaboonMethodId method, byte[] input) =>
            Testpkg.Pkg0.I2Wiring.InvokeUeba(method, input, new MockI2Either(), _rt, Ctx);

        protected override string JsonValue(Either<BaboonWiringError, string>.Right ok) => ok.Value;
        protected override object JsonError(Either<BaboonWiringError, string>.Left err) => err.Value;
        protected override byte[] UebaValue(Either<BaboonWiringError, byte[]>.Right ok) => ok.Value;
        protected override object UebaError(Either<BaboonWiringError, byte[]>.Left err) => err.Value;
    }

    // ==================== Cross-domain Muxer ====================
    // A single muxer composes the I1 (errors mode) and I2 (no-err mode)
    // services and routes each call by method.ServiceName.

    [TestFixture]
    public class MuxerWiringTests
    {
        private readonly BaboonCodecContext _ctx = BaboonCodecContext.Default;
        private readonly Testpkg.Pkg0.BaboonServiceRtDefault _rt =
            Testpkg.Pkg0.BaboonServiceRtDefault.Instance;

        private JsonMuxer<Either<BaboonWiringError, string>> NewJsonMuxer() =>
            new JsonMuxer<Either<BaboonWiringError, string>>(
                new Testpkg.Pkg0.I1JsonService(new MockI1Either(), _rt),
                new Testpkg.Pkg0.I2JsonService(new MockI2Either(), _rt));

        private UebaMuxer<Either<BaboonWiringError, byte[]>> NewUebaMuxer() =>
            new UebaMuxer<Either<BaboonWiringError, byte[]>>(
                new Testpkg.Pkg0.I1UebaService(new MockI1Either(), _rt),
                new Testpkg.Pkg0.I2UebaService(new MockI2Either(), _rt));

        [Test]
        public void JsonMuxer_RoutesToI1()
        {
            var method = new BaboonMethodId("I1", "testCall");
            var inputJson = Testpkg.Pkg0.I1.TestCall.In_JsonCodec.Instance
                .Encode(_ctx, new Testpkg.Pkg0.I1.TestCall.In())
                .ToString(Newtonsoft.Json.Formatting.None);

            var result = NewJsonMuxer().Invoke(method, inputJson, _ctx);

            Assert.That(result, Is.InstanceOf<Either<BaboonWiringError, string>.Right>());
            var right = (Either<BaboonWiringError, string>.Right)result;
            var decoded = Testpkg.Pkg0.I1.TestCall.Out_JsonCodec.Instance.Decode(_ctx, JToken.Parse(right.Value));
            Assert.That(decoded.I00, Is.EqualTo(42));
        }

        [Test]
        public void JsonMuxer_RoutesToI2()
        {
            var method = new BaboonMethodId("I2", "noErrCall");
            var inputJson = Testpkg.Pkg0.I2.NoErrCall.In_JsonCodec.Instance
                .Encode(_ctx, new Testpkg.Pkg0.I2.NoErrCall.In(123))
                .ToString(Newtonsoft.Json.Formatting.None);

            var result = NewJsonMuxer().Invoke(method, inputJson, _ctx);

            Assert.That(result, Is.InstanceOf<Either<BaboonWiringError, string>.Right>());
            var right = (Either<BaboonWiringError, string>.Right)result;
            var decoded = Testpkg.Pkg0.I2.NoErrCall.Out_JsonCodec.Instance.Decode(_ctx, JToken.Parse(right.Value));
            Assert.That(decoded.Result, Is.EqualTo("result_123"));
        }

        [Test]
        public void JsonMuxer_NoMatchingService()
        {
            var method = new BaboonMethodId("Nonexistent", "x");
            var ex = Assert.Throws<BaboonWiringException>(() => NewJsonMuxer().Invoke(method, "{}", _ctx));
            Assert.That(ex!.Error, Is.InstanceOf<BaboonWiringError.NoMatchingService>());
        }

        [Test]
        public void JsonMuxer_DuplicateService()
        {
            var ex = Assert.Throws<BaboonWiringException>(() =>
                new JsonMuxer<Either<BaboonWiringError, string>>(
                    new Testpkg.Pkg0.I1JsonService(new MockI1Either(), _rt),
                    new Testpkg.Pkg0.I1JsonService(new MockI1Either(), _rt)));
            Assert.That(ex!.Error, Is.InstanceOf<BaboonWiringError.DuplicateService>());
        }

        [Test]
        public void UebaMuxer_RoutesToI1()
        {
            var method = new BaboonMethodId("I1", "testCall");
            using var inputMs = new MemoryStream();
            using var inputWriter = new BinaryWriter(inputMs);
            Testpkg.Pkg0.I1.TestCall.In_UEBACodec.Instance.Encode(_ctx, inputWriter, new Testpkg.Pkg0.I1.TestCall.In());
            inputWriter.Flush();

            var result = NewUebaMuxer().Invoke(method, inputMs.ToArray(), _ctx);

            Assert.That(result, Is.InstanceOf<Either<BaboonWiringError, byte[]>.Right>());
            var right = (Either<BaboonWiringError, byte[]>.Right)result;
            using var outputMs = new MemoryStream(right.Value);
            using var outputReader = new BinaryReader(outputMs);
            var decoded = Testpkg.Pkg0.I1.TestCall.Out_UEBACodec.Instance.Decode(_ctx, outputReader);
            Assert.That(decoded.I00, Is.EqualTo(42));
        }

        [Test]
        public void UebaMuxer_RoutesToI2()
        {
            var method = new BaboonMethodId("I2", "noErrCall");
            using var inputMs = new MemoryStream();
            using var inputWriter = new BinaryWriter(inputMs);
            Testpkg.Pkg0.I2.NoErrCall.In_UEBACodec.Instance.Encode(_ctx, inputWriter, new Testpkg.Pkg0.I2.NoErrCall.In(456));
            inputWriter.Flush();

            var result = NewUebaMuxer().Invoke(method, inputMs.ToArray(), _ctx);

            Assert.That(result, Is.InstanceOf<Either<BaboonWiringError, byte[]>.Right>());
            var right = (Either<BaboonWiringError, byte[]>.Right)result;
            using var outputMs = new MemoryStream(right.Value);
            using var outputReader = new BinaryReader(outputMs);
            var decoded = Testpkg.Pkg0.I2.NoErrCall.Out_UEBACodec.Instance.Decode(_ctx, outputReader);
            Assert.That(decoded.Result, Is.EqualTo("result_456"));
        }

        [Test]
        public void UebaMuxer_NoMatchingService()
        {
            var method = new BaboonMethodId("Nonexistent", "x");
            var ex = Assert.Throws<BaboonWiringException>(() => NewUebaMuxer().Invoke(method, Array.Empty<byte>(), _ctx));
            Assert.That(ex!.Error, Is.InstanceOf<BaboonWiringError.NoMatchingService>());
        }
    }
}
