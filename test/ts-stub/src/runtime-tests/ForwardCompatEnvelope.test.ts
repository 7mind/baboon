// NOTE: This test references generated symbols (src/generated/fwde2e/**) which are
// copied into this stub only by `mdl :build :test-gen-regular-adt` (rsync + codegen
// into target/test-regular/ts-stub/). Run from the codegen'd copy.
//
// End-to-end proof of the JSON envelope's `$rv` (readable-min) bound
// (docs/forward-compat.md, "Envelope integration"): a facade that registers ONLY the
// old 1.0.0 domain version decodes envelopes produced by the 2.0.0 facade exactly where
// `$rv` says it can, under the Tolerant policy — and refuses under Lossless or when no
// `$rv` was published.
import { describe, expect, test } from 'vitest';
import { BaboonCodecContext, BaboonTypeMeta } from '../generated/BaboonSharedRuntime';
import { BaboonCodecsFacade, ForwardReadPolicy } from '../generated/BaboonCodecsFacade';
import { DomainFwde2eFwdFacade } from '../generated/fwde2e/fwd/DomainFwde2eFwdFacade';

import { FwdAppendVar, FwdEnumHost, FwdMidInsert, FwdStable } from '../generated/fwde2e/fwd/index';
import { FwdEnumGrows } from '../generated/fwde2e/fwd/FwdEnumGrows';

import { FwdAppendVar as FwdAppendVarV1 } from '../generated/fwde2e/fwd/v1_0_0/FwdAppendVar';
import { FwdMidInsert as FwdMidInsertV1 } from '../generated/fwde2e/fwd/v1_0_0/FwdMidInsert';
import { FwdStable as FwdStableV1 } from '../generated/fwde2e/fwd/v1_0_0/FwdStable';
import { fwdV1, makeReader, unwrap } from './EnvelopeFixtures';

const DOMAIN = 'fwde2e.fwd';

// a reader deployed before 2.0.0 existed: knows fwde2e.fwd 1.0.0 only
function oldReader(policy: ForwardReadPolicy): BaboonCodecsFacade {
    return makeReader([fwdV1], policy);
}

const writer = new DomainFwde2eFwdFacade();

function envelope(value: FwdAppendVar | FwdMidInsert | FwdStable | FwdEnumHost): Record<string, unknown> {
    return unwrap(writer.encodeToJson(BaboonCodecContext.Compact, value)) as Record<string, unknown>;
}

describe('JSON envelope $rv (fwde2e.fwd)', () => {
    test('writer publishes $rv only where the json-additive bound is older than the identical bound', () => {
        const appended = envelope(new FwdAppendVar(42, 'hello', 'appended'));
        expect(appended['$v']).toBe('2.0.0');
        expect(appended['$uv']).toBeUndefined();
        expect(appended['$rv']).toBe('1.0.0');

        expect(envelope(new FwdMidInsert(7, 99, 'zed'))['$rv']).toBe('1.0.0');

        const stable = envelope(new FwdStable('same'));
        expect(stable['$uv']).toBe('1.0.0');
        expect(stable['$rv']).toBeUndefined();

        const enumHost = envelope(new FwdEnumHost(FwdEnumGrows.C));
        expect(enumHost['$uv']).toBeUndefined();
        expect(enumHost['$rv']).toBeUndefined();

        expect(FwdAppendVar.BaboonMinReaderVersions['identical']).toBe(FwdAppendVar.BaboonSameInVersions[0]);
        expect(FwdAppendVar.BaboonMinReaderVersions['json-additive']).toBe('1.0.0');
    });

    test('Tolerant old reader decodes newer json-additive payloads with its own codec, dropping unknown fields', () => {
        const reader = oldReader(ForwardReadPolicy.Tolerant);

        const appended = unwrap(reader.decodeFromJson(envelope(new FwdAppendVar(42, 'hello', 'appended')))) as FwdAppendVarV1;
        expect(appended).toBeInstanceOf(FwdAppendVarV1);
        expect(appended.a).toBe(42);
        expect(appended.b).toBe('hello');

        const inserted = unwrap(reader.decodeFromJson(envelope(new FwdMidInsert(7, 99, 'zed')))) as FwdMidInsertV1;
        expect(inserted.a).toBe(7);
        expect(inserted.z).toBe('zed');

        const stable = unwrap(reader.decodeFromJson(envelope(new FwdStable('same')))) as FwdStableV1;
        expect(stable.s).toBe('same');
    });

    test('Lossless old reader refuses newer payloads unless byte-identical', () => {
        const reader = oldReader(ForwardReadPolicy.Lossless);
        expect(reader.decodeFromJson(envelope(new FwdAppendVar(42, 'hello', 'appended'))).tag).toBe('Left');
        const stable = unwrap(reader.decodeFromJson(envelope(new FwdStable('same')))) as FwdStableV1;
        expect(stable.s).toBe('same');
    });

    test('no published bound: the old reader refuses under either policy', () => {
        const enumHost = envelope(new FwdEnumHost(FwdEnumGrows.C));
        expect(oldReader(ForwardReadPolicy.Tolerant).decodeFromJson(enumHost).tag).toBe('Left');
        expect(oldReader(ForwardReadPolicy.Lossless).decodeFromJson(enumHost).tag).toBe('Left');
    });

    test('envelope round-trips $rv through readMetaJson', () => {
        const meta = BaboonTypeMeta.readMetaJson(envelope(new FwdAppendVar(1, 'b', 't')))!;
        expect(meta.domainVersion).toBe('2.0.0');
        expect(meta.domainVersionMinCompat).toBe('2.0.0');
        expect(meta.domainVersionReadableMin).toBe('1.0.0');
        expect(meta.versionReadableMin()?.domainVersion).toBe('1.0.0');
        expect(meta.versionMinCompat()).toBeUndefined();
        // five-argument construction keeps readable-min = minCompat (pre-$rv envelopes)
        const legacy = new BaboonTypeMeta(1, DOMAIN, '2.0.0', '1.5.0', 'T');
        expect(legacy.domainVersionReadableMin).toBe('1.5.0');
    });
});
