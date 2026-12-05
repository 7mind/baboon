// A JSON integer outside the range of its type is a decode failure, never another value
// (docs/json-codecs.md, "Integer ranges").
//
// Uses the my.ok.intrange fixture (IntValues: a member of every integer type; IntKeys: a map
// keyed by every integer type); generated symbols are produced by mdl :test-gen-regular-adt.

import { describe, expect, test } from "vitest";

import { BaboonCodecContext, BaboonDecoderFailure } from "../generated/BaboonSharedRuntime";
import { IntKeys, IntKeys_JsonCodec } from "../generated/my/ok/intrange/IntKeys";
import { IntValues, IntValues_JsonCodec } from "../generated/my/ok/intrange/IntValues";

interface Range {
    min: bigint;
    max: bigint;
}

interface Member extends Range {
    value: (v: IntValues) => bigint;
}

interface Key extends Range {
    keys: (v: IntKeys) => bigint[];
}

const signed = (bits: bigint): Range => ({ min: -(1n << (bits - 1n)), max: (1n << (bits - 1n)) - 1n });
const unsigned = (bits: bigint): Range => ({ min: 0n, max: (1n << bits) - 1n });
const bigints = (keys: Iterable<number | bigint>): bigint[] => [...keys].map((k) => BigInt(k));

const members: Record<string, Member> = {
    i08: { ...signed(8n), value: (v) => BigInt(v.vi08) },
    i16: { ...signed(16n), value: (v) => BigInt(v.vi16) },
    i32: { ...signed(32n), value: (v) => BigInt(v.vi32) },
    i64: { ...signed(64n), value: (v) => v.vi64 },
    u08: { ...unsigned(8n), value: (v) => BigInt(v.vu08) },
    u16: { ...unsigned(16n), value: (v) => BigInt(v.vu16) },
    u32: { ...unsigned(32n), value: (v) => BigInt(v.vu32) },
    u64: { ...unsigned(64n), value: (v) => v.vu64 },
};

const keys: Record<string, Key> = {
    i08: { ...signed(8n), keys: (v) => bigints(v.mi08.keys()) },
    i16: { ...signed(16n), keys: (v) => bigints(v.mi16.keys()) },
    i32: { ...signed(32n), keys: (v) => bigints(v.mi32.keys()) },
    i64: { ...signed(64n), keys: (v) => bigints(v.mi64.keys()) },
    u08: { ...unsigned(8n), keys: (v) => bigints(v.mu08.keys()) },
    u16: { ...unsigned(16n), keys: (v) => bigints(v.mu16.keys()) },
    u32: { ...unsigned(32n), keys: (v) => bigints(v.mu32.keys()) },
    u64: { ...unsigned(64n), keys: (v) => bigints(v.mu64.keys()) },
};

const memberTypes = Object.keys(members);
const keyTypes = Object.keys(keys);

const member = (tpe: string): Member => {
    const m = members[tpe];
    if (m === undefined) throw new Error(`test setup: no member of ${tpe}`);
    return m;
};

const key = (tpe: string): Key => {
    const k = keys[tpe];
    if (k === undefined) throw new Error(`test setup: no map keyed by ${tpe}`);
    return k;
};

const ctx = BaboonCodecContext.Compact;

// The 64-bit types travel as decimal strings; the decoders read the JSON-number form as well.
const wireForms = (tpe: string, value: bigint): string[] =>
    tpe === "i64" || tpe === "u64" ? [`"${value}"`, value.toString()] : [value.toString()];

const decodeValue = (tpe: string, literal: string): bigint => {
    const fields = memberTypes.map((other) => `"v${other}":${other === tpe ? literal : "0"}`);
    return member(tpe).value(IntValues_JsonCodec.instance.decode(ctx, JSON.parse(`{${fields.join(",")}}`)));
};

const decodeKeys = (tpe: string, candidate: bigint): bigint[] => {
    const fields = keyTypes.map((other) => `"m${other}":${other === tpe ? `{"${candidate}":"v"}` : "{}"}`);
    return key(tpe).keys(IntKeys_JsonCodec.instance.decode(ctx, JSON.parse(`{${fields.join(",")}}`)));
};

// The literals that were not refused, each with what it was decoded as.
const accepted = (tpe: string, literals: string[]): string[] =>
    literals.flatMap((literal) => {
        try {
            return [`${tpe}: ${literal} decoded as ${decodeValue(tpe, literal)}`];
        } catch (_refusal) {
            return [];
        }
    });

const acceptedKeys = (tpe: string, candidates: bigint[]): string[] =>
    candidates.flatMap((candidate) => {
        try {
            return [`${tpe}: key ${candidate} decoded as ${decodeKeys(tpe, candidate)}`];
        } catch (_refusal) {
            return [];
        }
    });

// The message spells the accepted literals out: the default one abbreviates the array.
const expectRefused = (acceptedLiterals: string[]) => expect(acceptedLiterals, acceptedLiterals.join("; ")).toEqual([]);

describe("JSON integers are decoded within the range of their type", () => {
    test.each(memberTypes)("%s: the least and the greatest value decode", (tpe) => {
        for (const value of [member(tpe).min, member(tpe).max]) {
            expect(decodeValue(tpe, wireForms(tpe, value)[0]!)).toBe(value);
        }
    });

    test.each(memberTypes)("%s: the value below the least is refused", (tpe) => {
        expectRefused(accepted(tpe, wireForms(tpe, member(tpe).min - 1n)));
    });

    test.each(memberTypes)("%s: the value above the greatest is refused", (tpe) => {
        expectRefused(accepted(tpe, wireForms(tpe, member(tpe).max + 1n)));
    });

    // 2^32 + 1, 2^8 + 1, 2^16 + 1 and 2^64 + 1 wrap to 1 when narrowed; -1 wraps to the greatest
    // value of an unsigned type.
    test.each([
        ["i32", "4294967297"],
        ["i32", "18446744073709551617"],
        ["i08", "257"],
        ["i16", "65537"],
        ["i64", "18446744073709551617"],
        ["i64", '"18446744073709551617"'],
        ["u08", "257"],
        ["u16", "65537"],
        ["u32", "4294967297"],
        ["u64", "18446744073709551617"],
        ["u64", '"18446744073709551617"'],
        ["u08", "-1"],
        ["u16", "-1"],
        ["u32", "-1"],
        ["u64", "-1"],
        ["u64", '"-1"'],
    ])("%s: %s, which narrowing would bring into the range, is refused", (tpe, literal) => {
        expectRefused(accepted(tpe, [literal]));
    });

    test.each(memberTypes)("%s: a value out of range is a decoder failure that names the type", (tpe) => {
        const literal = wireForms(tpe, member(tpe).max + 1n)[0]!;
        expect(() => decodeValue(tpe, literal)).toThrow(BaboonDecoderFailure);
        expect(() => decodeValue(tpe, literal)).toThrow(`${tpe} out of range`);
    });

    // JSON.parse has already rounded a numeric token beyond Number.MAX_SAFE_INTEGER, so the
    // JSON-number form of a 64-bit value decodes exactly up to that bound and is refused above it.
    test.each(["i64", "u64"])("%s: the number form decodes exactly while a double holds it", (tpe) => {
        expect(decodeValue(tpe, Number.MAX_SAFE_INTEGER.toString())).toBe(BigInt(Number.MAX_SAFE_INTEGER));
        expectRefused(accepted(tpe, ["9007199254740993"]));
    });

    test.each(keyTypes)("%s: the least and the greatest map key decode", (tpe) => {
        for (const candidate of [key(tpe).min, key(tpe).max]) {
            expect(decodeKeys(tpe, candidate)).toEqual([candidate]);
        }
    });

    test.each(keyTypes)("%s: the map key below the least is refused", (tpe) => {
        expectRefused(acceptedKeys(tpe, [key(tpe).min - 1n]));
    });

    test.each(keyTypes)("%s: the map key above the greatest is refused", (tpe) => {
        expectRefused(acceptedKeys(tpe, [key(tpe).max + 1n]));
    });

    // 2^64 + 1 wraps to 1 when narrowed.
    test.each(keyTypes)("%s: a map key that narrowing would bring into the range is refused", (tpe) => {
        expectRefused(acceptedKeys(tpe, [(1n << 64n) + 1n]));
    });

    // A `number` holds values beyond the ranges of these three types, so the runtime checks the
    // key itself and names the type. 2^64 + 1 is not the canonical form of any `number`, and is
    // refused as malformed.
    test.each(["u08", "u16", "u32"])("%s: a map key out of range is a decoder failure that names the type", (tpe) => {
        for (const candidate of [-1n, key(tpe).max + 1n]) {
            expect(() => decodeKeys(tpe, candidate)).toThrow(BaboonDecoderFailure);
            expect(() => decodeKeys(tpe, candidate)).toThrow(`${tpe} out of range`);
        }
        expect(() => decodeKeys(tpe, (1n << 64n) + 1n)).toThrow(BaboonDecoderFailure);
    });
});
