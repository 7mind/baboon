import {BaboonBinReader, BaboonBinWriter, BaboonCodecContext, BaboonMethodId} from "./baboondefinitions/generated/BaboonSharedRuntime";
import {IBaboonServiceRt} from "./baboondefinitions/generated/testpkg/pkg0/baboon-service-rt";
import {I1} from "./baboondefinitions/generated/testpkg/pkg0/i1/service";
import {In} from "./baboondefinitions/generated/testpkg/pkg0/i1/testcall/in";
import {In as In_No_Err} from "./baboondefinitions/generated/testpkg/pkg0/i2/noerrcall/in";
import {Out as Out_No_Err} from "./baboondefinitions/generated/testpkg/pkg0/i2/noerrcall/out";
import {Out} from "./baboondefinitions/generated/testpkg/pkg0/i1/testcall/out";
import {I2} from "./baboondefinitions/generated/testpkg/pkg0/i2/service";
import {invokeJson_I1, invokeUeba_I1} from "./baboondefinitions/generated/testpkg/pkg0/i1/wiring";
import {invokeJson_I2, invokeUeba_I2} from "./baboondefinitions/generated/testpkg/pkg0/i2/wiring";

const ctx = BaboonCodecContext.Default;

type Tagged<S> =
    | { readonly tag: "Success"; readonly value: S }
    | { readonly tag: "Failure"; readonly error: unknown };

export function defineWiringCases(
    label: string,
    rt: IBaboonServiceRt,
    mocks: { mockI1: I1; failingI1: I1; throwingI1: I1; mockI2: I2; testCall2Json: () => string },
): void {
    const { mockI1, failingI1, throwingI1, mockI2, testCall2Json } = mocks;

    describe(`I1 JSON wiring (${label})`, () => {
        test("testCall returns Success", () => {
            const method: BaboonMethodId = { serviceName: "I1", methodName: "testCall" };
            const inputJson = JSON.stringify(In.jsonCodec().encode(BaboonCodecContext.Default, new In()));
            const result = invokeJson_I1(method, inputJson, mockI1, rt, ctx) as Tagged<string>;
            expect(result.tag).toBe("Success");
            if (result.tag === "Success") {
                const decoded = Out.jsonCodec().decode(BaboonCodecContext.Default, JSON.parse(result.value));
                expect(decoded.i00).toBe(42);
            }
        });

        test("testCall2 returns Success", () => {
            const method: BaboonMethodId = { serviceName: "I1", methodName: "testCall2" };
            const inputJson = testCall2Json();
            const result = invokeJson_I1(method, inputJson, mockI1, rt, ctx) as Tagged<string>;
            expect(result.tag).toBe("Success");
        });

        test("returns Failure for domain error", () => {
            const method: BaboonMethodId = { serviceName: "I1", methodName: "testCall" };
            const inputJson = JSON.stringify(In.jsonCodec().encode(BaboonCodecContext.Default, new In()));
            const result = invokeJson_I1(method, inputJson, failingI1, rt, ctx) as Tagged<string>;
            expect(result.tag).toBe("Failure");
        });

        test("returns Failure for unknown method", () => {
            const method: BaboonMethodId = { serviceName: "I1", methodName: "nonexistent" };
            const result = invokeJson_I1(method, "{}", mockI1, rt, ctx) as Tagged<string>;
            expect(result.tag).toBe("Failure");
        });

        test("returns Failure for bad input", () => {
            const method: BaboonMethodId = { serviceName: "I1", methodName: "testCall" };
            const result = invokeJson_I1(method, "not valid json!!", mockI1, rt, ctx) as Tagged<string>;
            expect(result.tag).toBe("Failure");
        });

        test("returns Failure when service throws", () => {
            const method: BaboonMethodId = { serviceName: "I1", methodName: "testCall" };
            const inputJson = JSON.stringify(In.jsonCodec().encode(BaboonCodecContext.Default, new In()));
            const result = invokeJson_I1(method, inputJson, throwingI1, rt, ctx) as Tagged<string>;
            expect(result.tag).toBe("Failure");
        });
    });

    describe(`I1 UEBA wiring (${label})`, () => {
        test("testCall returns Success", () => {
            const method: BaboonMethodId = { serviceName: "I1", methodName: "testCall" };
            const writer = new BaboonBinWriter();
            In.binCodec().encode(ctx, new In(), writer);
            const result = invokeUeba_I1(method, writer.toBytes(), mockI1, rt, ctx) as Tagged<Uint8Array>;
            expect(result.tag).toBe("Success");
            if (result.tag === "Success") {
                const reader = new BaboonBinReader(result.value);
                const decoded = Out.binCodec().decode(ctx, reader);
                expect(decoded.i00).toBe(42);
            }
        });

        test("returns Failure for unknown method", () => {
            const method: BaboonMethodId = { serviceName: "I1", methodName: "nonexistent" };
            const result = invokeUeba_I1(method, new Uint8Array(0), mockI1, rt, ctx) as Tagged<Uint8Array>;
            expect(result.tag).toBe("Failure");
        });

        test("returns Failure when service throws", () => {
            const method: BaboonMethodId = { serviceName: "I1", methodName: "testCall" };
            const writer = new BaboonBinWriter();
            In.binCodec().encode(ctx, new In(), writer);
            const result = invokeUeba_I1(method, writer.toBytes(), throwingI1, rt, ctx) as Tagged<Uint8Array>;
            expect(result.tag).toBe("Failure");
        });
    });

    describe(`I2 JSON wiring (${label})`, () => {
        test("noErrCall returns Success", () => {
            const method: BaboonMethodId = { serviceName: "I2", methodName: "noErrCall" };
            const inputJson = JSON.stringify(In_No_Err.jsonCodec().encode(BaboonCodecContext.Default, new In_No_Err(123)));
            const result = invokeJson_I2(method, inputJson, mockI2, rt, ctx) as Tagged<string>;
            expect(result.tag).toBe("Success");
            if (result.tag === "Success") {
                const decoded = Out_No_Err.jsonCodec().decode(BaboonCodecContext.Default, JSON.parse(result.value));
                expect(decoded.result).toBe("123");
            }
        });
    });

    describe(`I2 UEBA wiring (${label})`, () => {
        test("noErrCall returns Success", () => {
            const method: BaboonMethodId = { serviceName: "I2", methodName: "noErrCall" };
            const writer = new BaboonBinWriter();
            In_No_Err.binCodec().encode(ctx, new In_No_Err(456), writer);
            const result = invokeUeba_I2(method, writer.toBytes(), mockI2, rt, ctx) as Tagged<Uint8Array>;
            expect(result.tag).toBe("Success");
            if (result.tag === "Success") {
                const reader = new BaboonBinReader(result.value);
                const decoded = Out_No_Err.binCodec().decode(ctx, reader);
                expect(decoded.result).toBe("456");
            }
        });
    });
}
