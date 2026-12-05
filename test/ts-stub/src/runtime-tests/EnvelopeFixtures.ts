// NOTE: This module references generated symbols (src/generated/fwde2e/**) which are copied into
// this stub only by `mdl :build :test-gen-regular-adt` (rsync + codegen into
// target/test-regular/ts-stub/). Run from the codegen'd copy.
//
// Old-version readers shared by the envelope suites (BinEnvelopeV2, ForwardCompatBinEnvelope,
// ForwardCompatEnvelope). The generated per-version codec registries are module-private, so old
// readers are assembled from the exported per-type codecs.
import {
    AbstractBaboonConversions,
    AbstractBaboonJsonCodecs,
    AbstractBaboonUebaCodecs,
    BaboonBinCodec,
    BaboonCodecContext,
    BaboonDomainVersion,
    BaboonEither,
    BaboonGenerated,
    BaboonJsonCodec,
    BaboonMeta,
    Lazy,
} from '../generated/BaboonSharedRuntime';
import { BaboonCodecsFacade, ForwardReadPolicy } from '../generated/BaboonCodecsFacade';

import { FwdAppendVar as FwdAppendVarV1, FwdAppendVar_JsonCodec as FwdAppendVarV1_JsonCodec, FwdAppendVar_UEBACodec as FwdAppendVarV1_UEBACodec } from '../generated/fwde2e/fwd/v1_0_0/FwdAppendVar';
import { FwdMidInsert as FwdMidInsertV1, FwdMidInsert_JsonCodec as FwdMidInsertV1_JsonCodec, FwdMidInsert_UEBACodec as FwdMidInsertV1_UEBACodec } from '../generated/fwde2e/fwd/v1_0_0/FwdMidInsert';
import { FwdStable as FwdStableV1, FwdStable_JsonCodec as FwdStableV1_JsonCodec, FwdStable_UEBACodec as FwdStableV1_UEBACodec } from '../generated/fwde2e/fwd/v1_0_0/FwdStable';
import { FwdEnumHost as FwdEnumHostV1, FwdEnumHost_JsonCodec as FwdEnumHostV1_JsonCodec, FwdEnumHost_UEBACodec as FwdEnumHostV1_UEBACodec } from '../generated/fwde2e/fwd/v1_0_0/FwdEnumHost';
import { ChainAppend as ChainAppendV1, ChainAppend_JsonCodec as ChainAppendV1_JsonCodec, ChainAppend_UEBACodec as ChainAppendV1_UEBACodec } from '../generated/fwde2e/chain/v1_0_0/ChainAppend';
import { ChainAppend as ChainAppendV2, ChainAppend_JsonCodec as ChainAppendV2_JsonCodec, ChainAppend_UEBACodec as ChainAppendV2_UEBACodec } from '../generated/fwde2e/chain/v2_0_0/ChainAppend';

type Registration = { typeId: string; json: BaboonJsonCodec<unknown>; ueba: BaboonBinCodec<unknown> };
export function versionModules(domain: string, version: string, regs: Registration[]) {
    class JsonCodecs extends AbstractBaboonJsonCodecs {
        constructor() { super(); for (const r of regs) this.register(r.typeId, new Lazy<BaboonJsonCodec<unknown>>(() => r.json)); }
    }
    class UebaCodecs extends AbstractBaboonUebaCodecs {
        constructor() { super(); for (const r of regs) this.register(r.typeId, new Lazy<BaboonBinCodec<unknown>>(() => r.ueba)); }
    }
    class Conversions implements AbstractBaboonConversions {
        public versionsFrom(): string[] { return []; }
        public versionTo(): string { return version; }
    }
    class Meta implements BaboonMeta {
        public sameInVersions(_typeId: string): string[] { return [version]; }
        public forwardReadableVersions(_typeId: string): { readonly [version: string]: string } { return { [version]: 'identical' }; }
    }
    return (f: BaboonCodecsFacade) =>
        f.register(new BaboonDomainVersion(domain, version), () => new JsonCodecs(), () => new UebaCodecs(), () => new Conversions(), () => new Meta());
}
const reg = (typeId: string, json: unknown, ueba: unknown): Registration =>
    ({ typeId, json: json as BaboonJsonCodec<unknown>, ueba: ueba as BaboonBinCodec<unknown> });
export const fwdV1 = versionModules('fwde2e.fwd', '1.0.0', [
    reg(FwdAppendVarV1.BaboonTypeIdentifier, FwdAppendVarV1_JsonCodec.instance, FwdAppendVarV1_UEBACodec.instance),
    reg(FwdMidInsertV1.BaboonTypeIdentifier, FwdMidInsertV1_JsonCodec.instance, FwdMidInsertV1_UEBACodec.instance),
    reg(FwdStableV1.BaboonTypeIdentifier, FwdStableV1_JsonCodec.instance, FwdStableV1_UEBACodec.instance),
    reg(FwdEnumHostV1.BaboonTypeIdentifier, FwdEnumHostV1_JsonCodec.instance, FwdEnumHostV1_UEBACodec.instance),
]);
export const chainV1 = versionModules('fwde2e.chain', '1.0.0', [reg(ChainAppendV1.BaboonTypeIdentifier, ChainAppendV1_JsonCodec.instance, ChainAppendV1_UEBACodec.instance)]);
export const chainV2 = versionModules('fwde2e.chain', '2.0.0', [reg(ChainAppendV2.BaboonTypeIdentifier, ChainAppendV2_JsonCodec.instance, ChainAppendV2_UEBACodec.instance)]);

// a fresh facade knowing only the given versions; without a policy it keeps the facade's default
export function makeReader(versions: ((f: BaboonCodecsFacade) => void)[], policy?: ForwardReadPolicy): BaboonCodecsFacade {
    const f = new BaboonCodecsFacade();
    for (const v of versions) v(f);
    if (policy !== undefined) f.forwardReadPolicy = policy;
    return f;
}

export function unwrap<L, R>(e: BaboonEither<L, R>): R {
    if (e.tag !== 'Right') throw new Error(`expected Right, got Left: ${String((e as { value: unknown }).value)}`);
    return e.value;
}
export function bin(writer: BaboonCodecsFacade, ctx: BaboonCodecContext, value: BaboonGenerated): Uint8Array { return unwrap(writer.encodeToBin(ctx, value)); }
