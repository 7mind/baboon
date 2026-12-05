import {BaboonCodecContext} from "./baboondefinitions/generated/BaboonSharedRuntime";
import { IBaboonServiceRt } from "./baboondefinitions/generated/testpkg/pkg0/baboon-service-rt";
import {Result, ResultServiceRt} from "./custom-containers";
import {I1} from "./baboondefinitions/generated/testpkg/pkg0/i1/service";
import {In} from "./baboondefinitions/generated/testpkg/pkg0/i1/testcall/in";
import {Out} from "./baboondefinitions/generated/testpkg/pkg0/i1/testcall/out";
import {Err} from "./baboondefinitions/generated/testpkg/pkg0/i1/testcall/err";
import {T7_Empty} from "./baboondefinitions/generated/testpkg/pkg0/T7_Empty";
import {I2} from "./baboondefinitions/generated/testpkg/pkg0/i2/service";
import {In as In_No_Err} from "./baboondefinitions/generated/testpkg/pkg0/i2/noerrcall/in";
import {Out as Out_No_Err} from "./baboondefinitions/generated/testpkg/pkg0/i2/noerrcall/out";
import {defineWiringCases} from "./wiring-cases";

const rt: IBaboonServiceRt = ResultServiceRt;

const mockI1: I1 = {
    testCall(arg: In): Result<Out, Err> {
        return {tag: "Success", value: new Out(42)};
    },
    testCall2(arg: T7_Empty): Result<T7_Empty, T7_Empty> {
        return {tag: "Success", value: new T7_Empty()};
    },
};

const failingI1: I1 = {
    testCall(arg: In): Result<Out, Err> {
        return {tag: "Failure", error: new Err("domain error")};
    },
    testCall2(arg: T7_Empty): Result<T7_Empty, T7_Empty> {
        return {tag: "Failure", error: new T7_Empty()};
    },
};

const throwingI1: I1 = {
    testCall(_arg: In): Result<Out, Err> {
        throw new Error("service error");
    },
    testCall2(_arg: T7_Empty): Result<T7_Empty, T7_Empty> {
        throw new Error("service error");
    },
};

const mockI2: I2 = {
    noErrCall(arg: In_No_Err): Out_No_Err {
        return new Out_No_Err(arg.value.toString());
    },
};

defineWiringCases("Result", rt, {
    mockI1,
    failingI1,
    throwingI1,
    mockI2,
    testCall2Json: () => JSON.stringify(T7_Empty.jsonCodec().encode(BaboonCodecContext.Default, new T7_Empty())),
});
