// A map key outside the range of its type is a decode failure, never another value
// (docs/json-codecs.md, "Integer ranges").
//
// The my.ok.intrange fixture has no map keyed by u08, u16 or u32 (int_range_decode_test.dart covers
// the key types it has), so the decoders the generated codecs call for those keys are exercised here.

import 'package:baboon_runtime/baboon_runtime.dart';
import 'package:test/test.dart';

void main() {
  final decoders = <String, (int Function(String), int)>{
    'u08': (BaboonJsonDecode.keyU08, 255),
    'u16': (BaboonJsonDecode.keyU16, 65535),
    'u32': (BaboonJsonDecode.keyU32, 4294967295),
  };

  group('JSON map keys of the narrow unsigned types are decoded within their range', () {
    for (final entry in decoders.entries) {
      final tpe = entry.key;
      final (decode, max) = entry.value;
      final outOfRange = throwsA(isA<BaboonDecoderFailure>().having((e) => e.message, 'message', contains('$tpe out of range')));

      test('$tpe: the least and the greatest key decode', () {
        expect(decode('0'), equals(0));
        expect(decode('$max'), equals(max));
      });

      test('$tpe: the key below the least is refused', () {
        expect(() => decode('-1'), outOfRange);
      });

      test('$tpe: the key above the greatest is refused', () {
        expect(() => decode('${max + 1}'), outOfRange);
      });

      // `int.parse` takes a hexadecimal literal, and reads one from 2^63 up as a negative integer.
      test('$tpe: a hexadecimal key decodes inside the range and is refused outside it', () {
        expect(decode('0x${max.toRadixString(16)}'), equals(max));
        expect(() => decode('0x${(max + 1).toRadixString(16)}'), outOfRange);
        expect(() => decode('0xffffffffffffffff'), outOfRange);
        expect(() => decode('-0x1'), outOfRange);
      });

      // 2^64 + 1 wraps to 1 when narrowed. It is beyond the carrier, whose parser refuses it.
      test('$tpe: a key that narrowing would bring into the range is refused', () {
        expect(() => decode('18446744073709551617'), throwsA(anything));
      });
    }
  });
}
