// A map key outside the range of its type is a decode failure, never another value
// (docs/json-codecs.md, "Integer ranges").
//
// The my.ok.intrange fixture has no map keyed by u08, u16 or u32 (IntRangeDecode.test.ts covers the
// key types it has), so the decoders the generated codecs call for those keys are exercised here.

import { describe, expect, test } from "vitest";

import { BaboonDecoderFailure, BaboonJsonDecode } from "../generated/BaboonSharedRuntime";

const decoders: [string, (key: string) => number, number][] = [
    ["u08", BaboonJsonDecode.keyU08, 255],
    ["u16", BaboonJsonDecode.keyU16, 65535],
    ["u32", BaboonJsonDecode.keyU32, 4294967295],
];

describe("JSON map keys of the narrow unsigned types are decoded within their range", () => {
    test.each(decoders)("%s: the least and the greatest key decode", (_tpe, decode, max) => {
        expect(decode("0")).toBe(0);
        expect(decode(max.toString())).toBe(max);
    });

    test.each(decoders)("%s: the key below the least is refused", (tpe, decode) => {
        expect(() => decode("-1")).toThrow(BaboonDecoderFailure);
        expect(() => decode("-1")).toThrow(`${tpe} out of range`);
    });

    test.each(decoders)("%s: the key above the greatest is refused", (tpe, decode, max) => {
        expect(() => decode((max + 1).toString())).toThrow(BaboonDecoderFailure);
        expect(() => decode((max + 1).toString())).toThrow(`${tpe} out of range`);
    });

    // 2^64 + 1 wraps to 1 when narrowed. A double does not hold it, so it is not the canonical
    // form of any number and is refused as malformed.
    test.each(decoders)("%s: a key that narrowing would bring into the range is refused", (_tpe, decode) => {
        expect(() => decode("18446744073709551617")).toThrow(BaboonDecoderFailure);
    });
});
