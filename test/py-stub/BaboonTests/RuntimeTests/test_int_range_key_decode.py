# A map key outside the range of its type is a decode failure, never another value
# (docs/json-codecs.md, "Integer ranges").
#
# The my.ok.intrange fixture has no map keyed by u08, u16 or u32 (test_int_range_decode.py covers
# the key types it has), so the types the generated models give those keys are exercised here.

import unittest

from pydantic import TypeAdapter, ValidationError

from BaboonDefinitions.Generated.baboon_runtime_shared import BaboonU08, BaboonU16, BaboonU32

# type -> (the validator of a map keyed by it, its greatest value)
KEYS = {
    "u08": (TypeAdapter(dict[BaboonU08, str]), (1 << 8) - 1),
    "u16": (TypeAdapter(dict[BaboonU16, str]), (1 << 16) - 1),
    "u32": (TypeAdapter(dict[BaboonU32, str]), (1 << 32) - 1),
}


class IntRangeKeyDecodeTest(unittest.TestCase):
    def test_the_least_and_the_greatest_key_decode(self):
        for tpe, (keyed, greatest) in KEYS.items():
            for key in (0, greatest):
                with self.subTest(tpe=tpe, key=key):
                    self.assertEqual({key: "v"}, keyed.validate_json('{"%d":"v"}' % key))

    # 2**64 + 1 wraps to 1 when narrowed.
    def test_a_key_out_of_range_is_refused(self):
        for tpe, (keyed, greatest) in KEYS.items():
            for key in (-1, greatest + 1, (1 << 64) + 1):
                with self.subTest(tpe=tpe, key=key):
                    with self.assertRaises(ValidationError):
                        keyed.validate_json('{"%d":"v"}' % key)


if __name__ == "__main__":
    unittest.main()
