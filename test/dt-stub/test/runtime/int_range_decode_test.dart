// A JSON integer outside the range of its type is a decode failure, never another value
// (docs/json-codecs.md, "Integer ranges").
//
// Uses the my.ok.intrange fixture (IntValues: a member of every integer type; IntKeys: a map
// keyed by every integer type); generated symbols are produced by mdl :test-gen-regular-adt.

import 'dart:convert';

import 'package:baboon_runtime/baboon_runtime.dart';
import 'package:dt_stub/my/ok/intrange/int_keys.dart';
import 'package:dt_stub/my/ok/intrange/int_values.dart';
import 'package:test/test.dart';

class Member {
  final BigInt min;
  final BigInt max;
  final BigInt Function(IntValues) value;

  const Member(this.min, this.max, this.value);
}

class Key {
  final BigInt min;
  final BigInt max;
  final List<BigInt> Function(IntKeys) keys;

  const Key(this.min, this.max, this.keys);
}

BigInt signedMin(int bits) => -(BigInt.one << (bits - 1));
BigInt signedMax(int bits) => (BigInt.one << (bits - 1)) - BigInt.one;
BigInt unsignedMax(int bits) => (BigInt.one << bits) - BigInt.one;

// `u64` is carried in a signed 64-bit int.
BigInt u64(int v) => BigInt.from(v).toUnsigned(64);

List<BigInt> bigints(Iterable<int> keys) => keys.map(BigInt.from).toList();

final members = <String, Member>{
  'i08': Member(signedMin(8), signedMax(8), (v) => BigInt.from(v.vi08)),
  'i16': Member(signedMin(16), signedMax(16), (v) => BigInt.from(v.vi16)),
  'i32': Member(signedMin(32), signedMax(32), (v) => BigInt.from(v.vi32)),
  'i64': Member(signedMin(64), signedMax(64), (v) => BigInt.from(v.vi64)),
  'u08': Member(BigInt.zero, unsignedMax(8), (v) => BigInt.from(v.vu08)),
  'u16': Member(BigInt.zero, unsignedMax(16), (v) => BigInt.from(v.vu16)),
  'u32': Member(BigInt.zero, unsignedMax(32), (v) => BigInt.from(v.vu32)),
  'u64': Member(BigInt.zero, unsignedMax(64), (v) => u64(v.vu64)),
};

final keys = <String, Key>{
  'i08': Key(signedMin(8), signedMax(8), (v) => bigints(v.mi08.keys)),
  'i16': Key(signedMin(16), signedMax(16), (v) => bigints(v.mi16.keys)),
  'i32': Key(signedMin(32), signedMax(32), (v) => bigints(v.mi32.keys)),
  'i64': Key(signedMin(64), signedMax(64), (v) => bigints(v.mi64.keys)),
  'u08': Key(BigInt.zero, unsignedMax(8), (v) => bigints(v.mu08.keys)),
  'u16': Key(BigInt.zero, unsignedMax(16), (v) => bigints(v.mu16.keys)),
  'u32': Key(BigInt.zero, unsignedMax(32), (v) => bigints(v.mu32.keys)),
  'u64': Key(BigInt.zero, unsignedMax(64), (v) => v.mu64.keys.map(u64).toList()),
};

final ctx = BaboonCodecContext.compact;

// The 64-bit types travel as decimal strings; the decoders read the JSON-number form as well.
List<String> wireForms(String tpe, BigInt value) =>
    tpe == 'i64' || tpe == 'u64' ? ['"$value"', '$value'] : ['$value'];

// A negative JSON number is the legacy signed form of `u64` (see below), so beneath the least
// value of `u64` the number form is refused only below the least 64-bit integer.
List<String> belowTheLeast(String tpe) =>
    tpe == 'u64' ? ['"-1"', '${signedMin(64) - BigInt.one}'] : wireForms(tpe, members[tpe]!.min - BigInt.one);

BigInt decodeValue(String tpe, String literal) {
  final fields = members.keys.map((other) => '"v$other":${other == tpe ? literal : '0'}');
  return members[tpe]!.value(IntValues_JsonCodec.instance.decode(ctx, jsonDecode('{${fields.join(',')}}')));
}

List<BigInt> decodeKeys(String tpe, BigInt key) => decodeSpelledKeys(tpe, '$key');

List<BigInt> decodeSpelledKeys(String tpe, String key) {
  final fields = keys.keys.map((other) => '"m$other":${other == tpe ? '{"$key":"v"}' : '{}'}');
  return keys[tpe]!.keys(IntKeys_JsonCodec.instance.decode(ctx, jsonDecode('{${fields.join(',')}}')));
}

// The literals that were not refused, each with what it was decoded as.
List<String> accepted(String tpe, List<String> literals) {
  final result = <String>[];
  for (final literal in literals) {
    try {
      result.add('$tpe: $literal decoded as ${decodeValue(tpe, literal)}');
    } catch (_) {
      // refused
    }
  }
  return result;
}

List<String> acceptedKeys(String tpe, List<BigInt> candidates) => acceptedSpelledKeys(tpe, [for (final key in candidates) '$key']);

List<String> acceptedSpelledKeys(String tpe, List<String> candidates) {
  final result = <String>[];
  for (final key in candidates) {
    try {
      result.add('$tpe: key $key decoded as ${decodeSpelledKeys(tpe, key)}');
    } catch (_) {
      // refused
    }
  }
  return result;
}

void main() {
  group('JSON integers are decoded within the range of their type', () {
    for (final entry in members.entries) {
      final tpe = entry.key;
      final member = entry.value;

      test('$tpe: the least and the greatest value decode', () {
        for (final value in [member.min, member.max]) {
          expect(decodeValue(tpe, wireForms(tpe, value).first), equals(value));
        }
      });

      test('$tpe: the value below the least is refused', () {
        expect(accepted(tpe, belowTheLeast(tpe)), isEmpty);
      });

      test('$tpe: the value above the greatest is refused', () {
        expect(accepted(tpe, wireForms(tpe, member.max + BigInt.one)), isEmpty);
      });
    }

    for (final entry in keys.entries) {
      final tpe = entry.key;
      final key = entry.value;

      test('$tpe: the least and the greatest map key decode', () {
        for (final k in [key.min, key.max]) {
          expect(decodeKeys(tpe, k), equals([k]));
        }
      });

      test('$tpe: the map key below the least is refused', () {
        expect(acceptedKeys(tpe, [key.min - BigInt.one]), isEmpty);
      });

      test('$tpe: the map key above the greatest is refused', () {
        expect(acceptedKeys(tpe, [key.max + BigInt.one]), isEmpty);
      });
    }

    // 2^32 + 1, 2^8 + 1, 2^16 + 1 and 2^64 + 1 wrap to 1 when narrowed; -1 wraps to the greatest
    // value of an unsigned type.
    for (final (tpe, literal) in [
      ('i32', '4294967297'),
      ('i32', '18446744073709551617'),
      ('i08', '257'),
      ('i16', '65537'),
      ('i64', '18446744073709551617'),
      ('i64', '"18446744073709551617"'),
      ('u08', '257'),
      ('u16', '65537'),
      ('u32', '4294967297'),
      ('u64', '18446744073709551617'),
      ('u64', '"18446744073709551617"'),
      ('u08', '-1'),
      ('u16', '-1'),
      ('u32', '-1'),
      ('u64', '"-1"'),
    ]) {
      test('$tpe: $literal, which narrowing would bring into the range, is refused', () {
        expect(accepted(tpe, [literal]), isEmpty);
      });
    }

    for (final tpe in members.keys) {
      test('$tpe: a number out of range is a decoder failure that names the type', () {
        final literal = '${members[tpe]!.max + BigInt.one}';
        expect(
          () => decodeValue(tpe, literal),
          throwsA(isA<BaboonDecoderFailure>().having((e) => e.message, 'message', contains('$tpe out of range'))),
        );
      });
    }

    // A writer with a signed carrier used to produce `u64` as a signed JSON number; documents
    // written that way keep decoding (docs/json-codecs.md, "64-bit integers").
    test('u64: a negative number is the legacy signed form', () {
      expect(decodeValue('u64', '-1'), equals(unsignedMax(64)));
      expect(decodeValue('u64', '${signedMin(64)}'), equals(signedMax(64) + BigInt.one));
    });

    // The JSON-number form of a 64-bit value, which older writers produced, decodes exactly while
    // it fits a signed 64-bit integer, which is how `jsonDecode` reads an integer literal.
    for (final (tpe, literal) in [
      ('i64', '-9223372036854775808'),
      ('i64', '9223372036854775807'),
      ('i64', '9007199254740993'),
      ('u64', '9007199254740993'),
      ('u64', '9223372036854775807'),
    ]) {
      test('$tpe: the number $literal decodes exactly', () {
        expect(decodeValue(tpe, literal), equals(BigInt.parse(literal)));
      });
    }

    // `jsonDecode` reads a longer integer literal as a double, which has already lost its digits:
    // the upper half of `u64` written as a number is refused rather than read as another value.
    test('u64: a number beyond a signed 64-bit integer is refused', () {
      expect(accepted('u64', ['9223372036854775808', '18446744073709551615']), isEmpty);
    });

    // `int.parse` reads the keys and the string form of `i64`. It takes a hexadecimal literal, and
    // reads one from 2^63 up as the negative integer of the same bits.
    for (final tpe in ['i08', 'i16', 'i32', 'i64', 'u08', 'u16', 'u32']) {
      test('$tpe: a hexadecimal map key from 2^63 up is refused', () {
        expect(acceptedSpelledKeys(tpe, ['0xffffffffffffffff', '0x8000000000000000']), isEmpty);
      });
    }

    test('i64: a hexadecimal string from 2^63 up is refused', () {
      expect(accepted('i64', ['"0xffffffffffffffff"', '"0x8000000000000000"']), isEmpty);
    });

    test('a spelling that `int.parse` reads still decodes inside the range', () {
      expect(decodeSpelledKeys('i08', '0x7f'), equals([BigInt.from(127)]));
      expect(decodeSpelledKeys('i08', '-0x80'), equals([BigInt.from(-128)]));
      expect(decodeSpelledKeys('i16', ' 12 '), equals([BigInt.from(12)]));
      expect(decodeSpelledKeys('i32', '+5'), equals([BigInt.from(5)]));
      expect(decodeSpelledKeys('i64', '0x7fffffffffffffff'), equals([signedMax(64)]));
      expect(decodeSpelledKeys('i64', '-0x8000000000000000'), equals([signedMin(64)]));
      expect(decodeValue('i64', '"0x7fffffffffffffff"'), equals(signedMax(64)));
      expect(decodeValue('i64', '"-0x8000000000000000"'), equals(signedMin(64)));
      expect(decodeValue('i64', '" 12 "'), equals(BigInt.from(12)));
      expect(decodeValue('i64', '"+5"'), equals(BigInt.from(5)));
    });

    // The keys of the narrow unsigned types pass the range check of the runtime, which names the
    // type; a hexadecimal key is read as `int.parse` reads it and is held to the same range.
    for (final tpe in ['u08', 'u16', 'u32']) {
      final max = keys[tpe]!.max;
      final outOfRange = throwsA(isA<BaboonDecoderFailure>().having((e) => e.message, 'message', contains('$tpe out of range')));

      test('$tpe: a map key out of range is a decoder failure that names the type', () {
        expect(() => decodeSpelledKeys(tpe, '-1'), outOfRange);
        expect(() => decodeKeys(tpe, max + BigInt.one), outOfRange);
      });

      test('$tpe: a hexadecimal map key decodes inside the range and is refused outside it', () {
        expect(decodeSpelledKeys(tpe, '0x${max.toRadixString(16)}'), equals([max]));
        expect(() => decodeSpelledKeys(tpe, '0x${(max + BigInt.one).toRadixString(16)}'), outOfRange);
        expect(() => decodeSpelledKeys(tpe, '0xffffffffffffffff'), outOfRange);
        expect(() => decodeSpelledKeys(tpe, '-0x1'), outOfRange);
      });

      // 2^64 + 1 wraps to 1 when narrowed. It is beyond the carrier, whose parser refuses it.
      test('$tpe: a map key that narrowing would bring into the range is refused', () {
        expect(acceptedSpelledKeys(tpe, ['18446744073709551617']), isEmpty);
      });
    }

    // The string form and the keys of `u64` were read exactly before: the greatest value in the
    // hexadecimal form is that value, and one more is out of range.
    test('u64: a hexadecimal string or key is read exactly', () {
      expect(decodeValue('u64', '"0xffffffffffffffff"'), equals(unsignedMax(64)));
      expect(decodeSpelledKeys('u64', '0xffffffffffffffff'), equals([unsignedMax(64)]));
      expect(accepted('u64', ['"0x10000000000000000"', '"-0x1"']), isEmpty);
      expect(acceptedSpelledKeys('u64', ['0x10000000000000000', '-0x1']), isEmpty);
    });

    // A number written with a fraction or an exponent arrives as a double; it is read as before
    // when the type holds it and refused when it does not.
    test('a number with a fraction or an exponent keeps to the range', () {
      expect(decodeValue('i32', '1e2'), equals(BigInt.from(100)));
      expect(decodeValue('u08', '255.0'), equals(BigInt.from(255)));
      expect(decodeValue('i64', '1e18'), equals(BigInt.from(10).pow(18)));
      expect(accepted('i32', ['1e10']), isEmpty);
      expect(accepted('u08', ['256.0', '-1.0']), isEmpty);
      expect(accepted('i64', ['1e19']), isEmpty);
      expect(accepted('u64', ['1e19', '1e20']), isEmpty);
    });

    // The double -2^63 is what `jsonDecode` makes of `-9223372036854775808.0` and of the integer
    // literals just below the range alike, so a double at or beyond 2^63 in magnitude is refused
    // for the value it may not be; the integer literal of the same value is read
    // (docs/json-codecs.md, "64-bit integers").
    test('a double at or beyond 2^63 in magnitude is refused, the least i64 with a fraction included', () {
      expect(decodeValue('i64', '-9223372036854775808'), equals(signedMin(64)));
      expect(decodeValue('u64', '-9223372036854775808'), equals(signedMax(64) + BigInt.one));
      expect(accepted('i64', ['-9223372036854775808.0', '-9223372036854775809', '9223372036854775807.0', '9223372036854775808.0']), isEmpty);
      expect(accepted('u64', ['-9223372036854775808.0', '-9223372036854775809', '9223372036854775807.0', '9223372036854775808.0']), isEmpty);
    });
  });
}
