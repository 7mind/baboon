// A JSON integer outside the range of its type is a decode failure, never another value
// (docs/json-codecs.md, "Integer ranges").
//
// Uses the my.ok.intrange fixture (IntValues: a member of every integer type; IntKeys: a map
// keyed by every integer type); generated symbols are produced by mdl :test-gen-regular-adt
// under target/test-regular/cs-stub/.
#nullable enable

using System;
using System.Collections.Generic;
using System.Linq;
using System.Numerics;
using Baboon.Runtime.Shared;
using My.Ok.Intrange;
using Newtonsoft.Json.Linq;
using NUnit.Framework;

namespace ConversionsTest
{
    [TestFixture]
    public class IntRangeDecodeTests
    {
        private static readonly BaboonCodecContext Ctx = BaboonCodecContext.Compact;

        private sealed record Member(string Name, BigInteger Min, BigInteger Max, Func<IntValues, BigInteger> Read);

        private sealed record Key(string Name, BigInteger Min, BigInteger Max, Func<IntKeys, IEnumerable<BigInteger>> Read);

        private static readonly IReadOnlyDictionary<string, Member> Members = new Dictionary<string, Member>
        {
            ["i08"] = new("vi08", sbyte.MinValue, sbyte.MaxValue, v => v.Vi08),
            ["i16"] = new("vi16", short.MinValue, short.MaxValue, v => v.Vi16),
            ["i32"] = new("vi32", int.MinValue, int.MaxValue, v => v.Vi32),
            ["i64"] = new("vi64", long.MinValue, long.MaxValue, v => v.Vi64),
            ["u08"] = new("vu08", byte.MinValue, byte.MaxValue, v => v.Vu08),
            ["u16"] = new("vu16", ushort.MinValue, ushort.MaxValue, v => v.Vu16),
            ["u32"] = new("vu32", uint.MinValue, uint.MaxValue, v => v.Vu32),
            ["u64"] = new("vu64", ulong.MinValue, ulong.MaxValue, v => v.Vu64),
        };

        private static readonly IReadOnlyDictionary<string, Key> Keys = new Dictionary<string, Key>
        {
            ["i08"] = new("mi08", sbyte.MinValue, sbyte.MaxValue, v => v.Mi08.Keys.Select(k => (BigInteger)k)),
            ["i16"] = new("mi16", short.MinValue, short.MaxValue, v => v.Mi16.Keys.Select(k => (BigInteger)k)),
            ["i32"] = new("mi32", int.MinValue, int.MaxValue, v => v.Mi32.Keys.Select(k => (BigInteger)k)),
            ["i64"] = new("mi64", long.MinValue, long.MaxValue, v => v.Mi64.Keys.Select(k => (BigInteger)k)),
            ["u08"] = new("mu08", byte.MinValue, byte.MaxValue, v => v.Mu08.Keys.Select(k => (BigInteger)k)),
            ["u16"] = new("mu16", ushort.MinValue, ushort.MaxValue, v => v.Mu16.Keys.Select(k => (BigInteger)k)),
            ["u32"] = new("mu32", uint.MinValue, uint.MaxValue, v => v.Mu32.Keys.Select(k => (BigInteger)k)),
            ["u64"] = new("mu64", ulong.MinValue, ulong.MaxValue, v => v.Mu64.Keys.Select(k => (BigInteger)k)),
        };

        private static readonly string[] Types = { "i08", "i16", "i32", "i64", "u08", "u16", "u32", "u64" };

        // The 64-bit types travel as decimal strings; the decoders read the JSON-number form as well.
        private static IEnumerable<string> WireForms(string tpe, BigInteger value)
        {
            if (tpe == "i64" || tpe == "u64")
            {
                yield return $"\"{value}\"";
            }
            yield return value.ToString();
        }

        private static IntValues DecodeValues(string tpe, string literal)
        {
            var fields = Members.Values.Select(m => $"\"{m.Name}\":{(m.Name == Members[tpe].Name ? literal : "0")}");
            return IntValues_JsonCodec.Instance.Decode(Ctx, JToken.Parse("{" + string.Join(",", fields) + "}"));
        }

        private static IntKeys DecodeKeys(string tpe, BigInteger key)
        {
            var fields = Keys.Values.Select(k => $"\"{k.Name}\":{(k.Name == Keys[tpe].Name ? $"{{\"{key}\":\"v\"}}" : "{}")}");
            return IntKeys_JsonCodec.Instance.Decode(Ctx, JToken.Parse("{" + string.Join(",", fields) + "}"));
        }

        // null when the literal is refused; otherwise what it was decoded as.
        private static string? Accepted(string tpe, string literal)
        {
            IntValues decoded;
            try
            {
                decoded = DecodeValues(tpe, literal);
            }
            catch (Exception)
            {
                return null;
            }
            return $"{tpe}: {literal} decoded as {Members[tpe].Read(decoded)}";
        }

        private static void AssertRefused(string tpe, IEnumerable<string> literals)
        {
            Assert.That(literals.Select(literal => Accepted(tpe, literal)).Where(accepted => accepted != null), Is.Empty);
        }

        private static void AssertKeyRefused(string tpe, BigInteger key)
        {
            IntKeys decoded;
            try
            {
                decoded = DecodeKeys(tpe, key);
            }
            catch (Exception)
            {
                return;
            }
            Assert.Fail($"{tpe}: key {key} decoded as {string.Join(", ", Keys[tpe].Read(decoded))}");
        }

        [TestCaseSource(nameof(Types))]
        public void TheLeastAndTheGreatestValueDecode(string tpe)
        {
            foreach (var value in new[] { Members[tpe].Min, Members[tpe].Max })
            {
                Assert.That(Members[tpe].Read(DecodeValues(tpe, WireForms(tpe, value).First())), Is.EqualTo(value), $"{tpe}: {value}");
            }
        }

        [TestCaseSource(nameof(Types))]
        public void TheValueBelowTheLeastIsRefused(string tpe)
        {
            AssertRefused(tpe, WireForms(tpe, Members[tpe].Min - 1));
        }

        [TestCaseSource(nameof(Types))]
        public void TheValueAboveTheGreatestIsRefused(string tpe)
        {
            AssertRefused(tpe, WireForms(tpe, Members[tpe].Max + 1));
        }

        // 2^32 + 1, 2^8 + 1, 2^16 + 1 and 2^64 + 1 wrap to 1 when narrowed; -1 wraps to the greatest
        // value of an unsigned type.
        [TestCase("i32", "4294967297")]
        [TestCase("i32", "18446744073709551617")]
        [TestCase("i08", "257")]
        [TestCase("i16", "65537")]
        [TestCase("i64", "18446744073709551617")]
        [TestCase("i64", "\"18446744073709551617\"")]
        [TestCase("u08", "257")]
        [TestCase("u16", "65537")]
        [TestCase("u32", "4294967297")]
        [TestCase("u64", "18446744073709551617")]
        [TestCase("u64", "\"18446744073709551617\"")]
        [TestCase("u08", "-1")]
        [TestCase("u16", "-1")]
        [TestCase("u32", "-1")]
        [TestCase("u64", "-1")]
        [TestCase("u64", "\"-1\"")]
        public void AValueThatNarrowingWouldBringIntoTheRangeIsRefused(string tpe, string literal)
        {
            AssertRefused(tpe, new[] { literal });
        }

        // The JSON-number form of a 64-bit value, which older writers produced, decodes exactly.
        // The cases stop at the greatest signed value: this backend does not read a `u64` above it
        // in the number form (the next test).
        [TestCase("i64", "-9223372036854775808")]
        [TestCase("i64", "9223372036854775807")]
        [TestCase("i64", "9007199254740993")]
        [TestCase("u64", "9007199254740993")]
        [TestCase("u64", "9223372036854775807")]
        public void TheNumberFormOfA64BitValueDecodesExactly(string tpe, string literal)
        {
            Assert.That(Members[tpe].Read(DecodeValues(tpe, literal)), Is.EqualTo(BigInteger.Parse(literal)));
        }

        // The limit that docs/json-codecs.md states for this backend ("64-bit integers"): Newtonsoft
        // holds a number above the greatest signed value as a BigInteger, which the reader does not
        // convert, so such a `u64` is read in the string form only.
        [TestCase("9223372036854775808")]
        [TestCase("18446744073709551615")]
        public void AU64AboveTheGreatestSignedValueIsReadInTheStringFormOnly(string literal)
        {
            AssertRefused("u64", new[] { literal });
            Assert.That(Members["u64"].Read(DecodeValues("u64", $"\"{literal}\"")), Is.EqualTo(BigInteger.Parse(literal)));
        }

        [TestCaseSource(nameof(Types))]
        public void TheLeastAndTheGreatestMapKeyDecode(string tpe)
        {
            foreach (var key in new[] { Keys[tpe].Min, Keys[tpe].Max })
            {
                Assert.That(Keys[tpe].Read(DecodeKeys(tpe, key)), Is.EqualTo(new[] { key }), $"{tpe}: key {key}");
            }
        }

        [TestCaseSource(nameof(Types))]
        public void TheMapKeyBelowTheLeastIsRefused(string tpe)
        {
            AssertKeyRefused(tpe, Keys[tpe].Min - 1);
        }

        [TestCaseSource(nameof(Types))]
        public void TheMapKeyAboveTheGreatestIsRefused(string tpe)
        {
            AssertKeyRefused(tpe, Keys[tpe].Max + 1);
        }
    }
}
