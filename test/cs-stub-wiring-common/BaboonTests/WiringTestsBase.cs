#nullable enable

using System;
using System.IO;
using Baboon.Runtime.Shared;
using Newtonsoft.Json.Linq;
using NUnit.Framework;

namespace ConversionsTest
{
    public enum I1Kind
    {
        Mock,
        Failing,
        Throwing,
    }

    // Dispatcher cases shared by the Either, Result and Outcome wiring lanes.
    // A lane's fixture supplies its mocks, its service runtime and its native
    // wiring result types: TJson/TUeba are what the generated wiring returns,
    // the Ok/Err parameters are the success and failure cases of that container.
    public abstract class WiringTestsBase<TJson, TJsonOk, TJsonErr, TUeba, TUebaOk, TUebaErr>
        where TJson : class
        where TJsonOk : TJson
        where TJsonErr : TJson
        where TUeba : class
        where TUebaOk : TUeba
        where TUebaErr : TUeba
    {
        protected readonly BaboonCodecContext Ctx = BaboonCodecContext.Default;

        protected abstract TJson InvokeI1Json(I1Kind kind, BaboonMethodId method, string input);
        protected abstract TUeba InvokeI1Ueba(I1Kind kind, BaboonMethodId method, byte[] input);
        protected abstract TJson InvokeI2Json(BaboonMethodId method, string input);
        protected abstract TUeba InvokeI2Ueba(BaboonMethodId method, byte[] input);

        protected abstract string JsonValue(TJsonOk ok);
        protected abstract object JsonError(TJsonErr err);
        protected abstract byte[] UebaValue(TUebaOk ok);
        protected abstract object UebaError(TUebaErr err);

        private string EncodeJson<T>(IBaboonJsonCodec<T> codec, T value)
        {
            return codec.Encode(Ctx, value).ToString(Newtonsoft.Json.Formatting.None);
        }

        private byte[] EncodeUeba<T>(IBaboonBinCodec<T> codec, T value)
        {
            using var inputMs = new MemoryStream();
            using var inputWriter = new BinaryWriter(inputMs);
            codec.Encode(Ctx, inputWriter, value);
            inputWriter.Flush();
            return inputMs.ToArray();
        }

        private T DecodeUeba<T>(IBaboonBinCodec<T> codec, byte[] output)
        {
            using var outputMs = new MemoryStream(output);
            using var outputReader = new BinaryReader(outputMs);
            return codec.Decode(Ctx, outputReader);
        }

        // ==================== I1 JSON Tests ====================

        [Test]
        public void I1_InvokeJson_testCall_Success()
        {
            var method = new BaboonMethodId("I1", "testCall");
            var inputJson = EncodeJson(
                Testpkg.Pkg0.I1.TestCall.In_JsonCodec.Instance, new Testpkg.Pkg0.I1.TestCall.In());

            var result = InvokeI1Json(I1Kind.Mock, method, inputJson);

            Assert.That(result, Is.InstanceOf<TJsonOk>());
            var outputToken = JToken.Parse(JsonValue((TJsonOk)result));
            var decoded = Testpkg.Pkg0.I1.TestCall.Out_JsonCodec.Instance.Decode(Ctx, outputToken);
            Assert.That(decoded.I00, Is.EqualTo(42));
        }

        [Test]
        public void I1_InvokeJson_testCall2_Success()
        {
            var method = new BaboonMethodId("I1", "testCall2");
            var inputJson = EncodeJson(
                Testpkg.Pkg0.T7_Empty_JsonCodec.Instance, new Testpkg.Pkg0.T7_Empty());

            var result = InvokeI1Json(I1Kind.Mock, method, inputJson);

            Assert.That(result, Is.InstanceOf<TJsonOk>());
        }

        [Test]
        public void I1_InvokeJson_DomainError()
        {
            var method = new BaboonMethodId("I1", "testCall");
            var inputJson = EncodeJson(
                Testpkg.Pkg0.I1.TestCall.In_JsonCodec.Instance, new Testpkg.Pkg0.I1.TestCall.In());

            var result = InvokeI1Json(I1Kind.Failing, method, inputJson);

            Assert.That(result, Is.InstanceOf<TJsonErr>());
            Assert.That(JsonError((TJsonErr)result), Is.InstanceOf<BaboonWiringError.CallFailed>());
        }

        [Test]
        public void I1_InvokeJson_NoMatchingMethod()
        {
            var method = new BaboonMethodId("I1", "nonexistent");

            var result = InvokeI1Json(I1Kind.Mock, method, "{}");

            Assert.That(result, Is.InstanceOf<TJsonErr>());
            Assert.That(JsonError((TJsonErr)result), Is.InstanceOf<BaboonWiringError.NoMatchingMethod>());
        }

        [Test]
        public void I1_InvokeJson_DecoderFailure()
        {
            var method = new BaboonMethodId("I1", "testCall");

            var result = InvokeI1Json(I1Kind.Mock, method, "not valid json!!");

            Assert.That(result, Is.InstanceOf<TJsonErr>());
            Assert.That(JsonError((TJsonErr)result), Is.InstanceOf<BaboonWiringError.DecoderFailed>());
        }

        [Test]
        public void I1_InvokeJson_ServiceThrows()
        {
            var method = new BaboonMethodId("I1", "testCall");
            var inputJson = EncodeJson(
                Testpkg.Pkg0.I1.TestCall.In_JsonCodec.Instance, new Testpkg.Pkg0.I1.TestCall.In());

            var result = InvokeI1Json(I1Kind.Throwing, method, inputJson);

            Assert.That(result, Is.InstanceOf<TJsonErr>());
            Assert.That(JsonError((TJsonErr)result), Is.InstanceOf<BaboonWiringError.CallFailed>());
        }

        // ==================== I1 UEBA Tests ====================

        [Test]
        public void I1_InvokeUeba_testCall_Success()
        {
            var method = new BaboonMethodId("I1", "testCall");
            var inputBytes = EncodeUeba(
                Testpkg.Pkg0.I1.TestCall.In_UEBACodec.Instance, new Testpkg.Pkg0.I1.TestCall.In());

            var result = InvokeI1Ueba(I1Kind.Mock, method, inputBytes);

            Assert.That(result, Is.InstanceOf<TUebaOk>());
            var decoded = DecodeUeba(
                Testpkg.Pkg0.I1.TestCall.Out_UEBACodec.Instance, UebaValue((TUebaOk)result));
            Assert.That(decoded.I00, Is.EqualTo(42));
        }

        [Test]
        public void I1_InvokeUeba_NoMatchingMethod()
        {
            var method = new BaboonMethodId("I1", "nonexistent");

            var result = InvokeI1Ueba(I1Kind.Mock, method, Array.Empty<byte>());

            Assert.That(result, Is.InstanceOf<TUebaErr>());
            Assert.That(UebaError((TUebaErr)result), Is.InstanceOf<BaboonWiringError.NoMatchingMethod>());
        }

        [Test]
        public void I1_InvokeUeba_ServiceThrows()
        {
            var method = new BaboonMethodId("I1", "testCall");
            var inputBytes = EncodeUeba(
                Testpkg.Pkg0.I1.TestCall.In_UEBACodec.Instance, new Testpkg.Pkg0.I1.TestCall.In());

            var result = InvokeI1Ueba(I1Kind.Throwing, method, inputBytes);

            Assert.That(result, Is.InstanceOf<TUebaErr>());
            Assert.That(UebaError((TUebaErr)result), Is.InstanceOf<BaboonWiringError.CallFailed>());
        }

        // ==================== I2 Tests (no err type) ====================

        [Test]
        public void I2_InvokeJson_noErrCall_Success()
        {
            var method = new BaboonMethodId("I2", "noErrCall");
            var inputJson = EncodeJson(
                Testpkg.Pkg0.I2.NoErrCall.In_JsonCodec.Instance, new Testpkg.Pkg0.I2.NoErrCall.In(123));

            var result = InvokeI2Json(method, inputJson);

            Assert.That(result, Is.InstanceOf<TJsonOk>());
            var outputToken = JToken.Parse(JsonValue((TJsonOk)result));
            var decoded = Testpkg.Pkg0.I2.NoErrCall.Out_JsonCodec.Instance.Decode(Ctx, outputToken);
            Assert.That(decoded.Result, Is.EqualTo("result_123"));
        }

        [Test]
        public void I2_InvokeUeba_noErrCall_Success()
        {
            var method = new BaboonMethodId("I2", "noErrCall");
            var inputBytes = EncodeUeba(
                Testpkg.Pkg0.I2.NoErrCall.In_UEBACodec.Instance, new Testpkg.Pkg0.I2.NoErrCall.In(456));

            var result = InvokeI2Ueba(method, inputBytes);

            Assert.That(result, Is.InstanceOf<TUebaOk>());
            var decoded = DecodeUeba(
                Testpkg.Pkg0.I2.NoErrCall.Out_UEBACodec.Instance, UebaValue((TUebaOk)result));
            Assert.That(decoded.Result, Is.EqualTo("result_456"));
        }
    }
}
