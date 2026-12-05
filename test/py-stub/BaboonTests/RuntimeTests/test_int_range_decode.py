# A JSON integer outside the range of its type is a decode failure, never another value
# (docs/json-codecs.md, "Integer ranges").
#
# Uses the my.ok.intrange fixture (IntValues: a member of every integer type; IntKeys: a map
# keyed by every integer type); generated symbols are produced by mdl :test-gen-regular-adt.

import unittest

from pydantic import ValidationError

from BaboonDefinitions.Generated.baboon_codecs import BaboonCodecContext
from BaboonDefinitions.Generated.baboon_runtime_shared import int_in_range
from BaboonDefinitions.Generated.baboon_service_wiring import BaboonMethodId, BaboonWiringException
from BaboonDefinitions.Generated.my.ok.intrange.IntKeys import IntKeys_JsonCodec
from BaboonDefinitions.Generated.my.ok.intrange.IntValues import IntValues, IntValues_JsonCodec
from BaboonDefinitions.Generated.my.ok.m29.IntStrCrud import IntStrCrud
from BaboonDefinitions.Generated.my.ok.m29.IntStrCrud_Client import IntStrCrudClient
from BaboonDefinitions.Generated.my.ok.m29.IntStrCrud_Wiring import invoke_json_IntStrCrud


def signed(bits: int) -> tuple[int, int]:
    return -(1 << (bits - 1)), (1 << (bits - 1)) - 1


def unsigned(bits: int) -> tuple[int, int]:
    return 0, (1 << bits) - 1


# type -> (least, greatest); the member of IntValues is "v" + type, the map of IntKeys "m" + type.
RANGES = {
    "i08": signed(8),
    "i16": signed(16),
    "i32": signed(32),
    "i64": signed(64),
    "u08": unsigned(8),
    "u16": unsigned(16),
    "u32": unsigned(32),
    "u64": unsigned(64),
}


# The 64-bit types travel as decimal strings; the decoders read the JSON-number form as well.
def wire_forms(tpe: str, value: int) -> list[str]:
    return [f'"{value}"', str(value)] if tpe in ("i64", "u64") else [str(value)]


class IntRangeDecodeTest(unittest.TestCase):
    ctx = BaboonCodecContext.Compact

    def decode_value(self, tpe: str, literal: str) -> int:
        fields = ",".join(f'"v{other}":{literal if other == tpe else "0"}' for other in RANGES)
        return getattr(IntValues_JsonCodec.instance().decode(self.ctx, "{" + fields + "}"), "v" + tpe)

    def decode_keys(self, tpe: str, key: int) -> list[int]:
        fields = ",".join(f'"m{other}":' + ('{"%d":"v"}' % key if other == tpe else "{}") for other in RANGES)
        return list(getattr(IntKeys_JsonCodec.instance().decode(self.ctx, "{" + fields + "}"), "m" + tpe).keys())

    def assert_refused(self, tpe: str, literal: str):
        with self.subTest(tpe=tpe, literal=literal):
            try:
                decoded = self.decode_value(tpe, literal)
            except Exception:
                return
            self.fail(f"{tpe}: {literal} decoded as {decoded}")

    def assert_key_refused(self, tpe: str, key: int):
        with self.subTest(tpe=tpe, key=key):
            try:
                decoded = self.decode_keys(tpe, key)
            except Exception:
                return
            self.fail(f"{tpe}: key {key} decoded as {decoded}")

    def test_the_least_and_the_greatest_value_decode(self):
        for tpe, bounds in RANGES.items():
            for value in bounds:
                with self.subTest(tpe=tpe, value=value):
                    self.assertEqual(value, self.decode_value(tpe, wire_forms(tpe, value)[0]))

    def test_the_value_below_the_least_is_refused(self):
        for tpe, (least, _) in RANGES.items():
            for literal in wire_forms(tpe, least - 1):
                self.assert_refused(tpe, literal)

    def test_the_value_above_the_greatest_is_refused(self):
        for tpe, (_, greatest) in RANGES.items():
            for literal in wire_forms(tpe, greatest + 1):
                self.assert_refused(tpe, literal)

    # 2**32 + 1, 2**8 + 1, 2**16 + 1 and 2**64 + 1 wrap to 1 when narrowed; -1 wraps to the
    # greatest value of an unsigned type.
    def test_a_value_that_narrowing_would_bring_into_the_range_is_refused(self):
        for tpe, literal in [
            ("i32", "4294967297"),
            ("i32", "18446744073709551617"),
            ("i08", "257"),
            ("i16", "65537"),
            ("i64", "18446744073709551617"),
            ("i64", '"18446744073709551617"'),
            ("u08", "257"),
            ("u16", "65537"),
            ("u32", "4294967297"),
            ("u64", "18446744073709551617"),
            ("u64", '"18446744073709551617"'),
            ("u08", "-1"),
            ("u16", "-1"),
            ("u32", "-1"),
            ("u64", "-1"),
            ("u64", '"-1"'),
        ]:
            self.assert_refused(tpe, literal)

    # The JSON-number form of a 64-bit value, which older writers produced, decodes exactly.
    def test_the_number_form_of_a_64_bit_value_decodes_exactly(self):
        for tpe, literal in [
            ("i64", "-9223372036854775808"),
            ("i64", "9223372036854775807"),
            ("i64", "9007199254740993"),
            ("u64", "9007199254740993"),
            ("u64", "18446744073709551615"),
        ]:
            with self.subTest(tpe=tpe, literal=literal):
                self.assertEqual(int(literal), self.decode_value(tpe, literal))

    def test_the_least_and_the_greatest_map_key_decode(self):
        for tpe, bounds in RANGES.items():
            for key in bounds:
                with self.subTest(tpe=tpe, key=key):
                    self.assertEqual([key], self.decode_keys(tpe, key))

    def test_a_map_key_below_the_least_or_above_the_greatest_is_refused(self):
        for tpe, (least, greatest) in RANGES.items():
            self.assert_key_refused(tpe, least - 1)
            self.assert_key_refused(tpe, greatest + 1)
            # 2**64 + 1 wraps to 1 when narrowed.
            self.assert_key_refused(tpe, (1 << 64) + 1)

    # A Python `int` holds values beyond the range of every type, so the range is a constraint of
    # the key's type, and pydantic reports the key that breaks it.
    def test_a_narrow_unsigned_map_key_out_of_range_is_a_validation_error(self):
        for tpe in ("u08", "u16", "u32"):
            for key in (-1, RANGES[tpe][1] + 1, (1 << 64) + 1):
                with self.subTest(tpe=tpe, key=key):
                    with self.assertRaises(ValidationError):
                        self.decode_keys(tpe, key)

    # The range belongs to the type of the member, so it holds for a model built in code as well.
    def test_a_model_is_not_constructed_with_a_value_out_of_range(self):
        zeros = {"v" + tpe: 0 for tpe in RANGES}
        for tpe, (least, greatest) in RANGES.items():
            for value in (least, greatest):
                with self.subTest(tpe=tpe, value=value):
                    self.assertEqual(value, getattr(IntValues(**{**zeros, "v" + tpe: value}), "v" + tpe))
            for value in (least - 1, greatest + 1):
                with self.subTest(tpe=tpe, value=value):
                    try:
                        constructed = IntValues(**{**zeros, "v" + tpe: value})
                    except Exception:
                        continue
                    self.fail(f"{tpe}: constructed with {getattr(constructed, 'v' + tpe)}")


class Recorder(IntStrCrud):
    def __init__(self):
        self.received = []

    def get(self, arg):
        self.received.append(arg)
        return "v"

    def put(self, arg):
        raise NotImplementedError


# A scalar argument or result of a service method does not pass through a model. Uses the
# my.ok.m29 fixture (IntStrCrud: get(i32): str, put(str): i32).
class IntRangeServiceScalarTest(unittest.TestCase):
    ctx = BaboonCodecContext.Compact

    def received_by_get(self, data: str):
        impl = Recorder()
        invoke_json_IntStrCrud(BaboonMethodId("IntStrCrud", "get"), data, impl, self.ctx)
        return impl.received[0]

    def returned_by_put(self, data: str):
        client = IntStrCrudClient(lambda service, method, sent: b"", lambda service, method, sent: data, self.ctx)
        return client.put_json("v")

    # What `json.loads` gave is what the handler always received: `1.0` is a float there.
    CASES = [("1", 1), ("1.0", 1.0), ("1.5", 1.5), ('"5"', "5"), ("-2147483648", -2147483648), ("2147483647", 2147483647)]
    # The range is judged on the number as written: a fraction does not bring `2147483647.5` in.
    OUT_OF_RANGE = ["2147483648", "-2147483649", "4294967297", "2147483648.0", "1e10", "2147483647.5", "-2147483648.5"]

    def test_a_narrow_scalar_argument_reaches_the_handler_as_json_gave_it(self):
        for data, expected in self.CASES:
            with self.subTest(data=data):
                received = self.received_by_get(data)
                self.assertEqual((type(expected), expected), (type(received), received))

    def test_a_narrow_scalar_argument_out_of_range_is_refused(self):
        for data in self.OUT_OF_RANGE:
            with self.subTest(data=data):
                with self.assertRaises(BaboonWiringException):
                    self.received_by_get(data)

    def test_a_narrow_scalar_result_reaches_the_caller_as_json_gave_it(self):
        for data, expected in self.CASES:
            with self.subTest(data=data):
                returned = self.returned_by_put(data)
                self.assertEqual((type(expected), expected), (type(returned), returned))

    def test_a_narrow_scalar_result_out_of_range_is_refused(self):
        for data in self.OUT_OF_RANGE:
            with self.subTest(data=data):
                try:
                    returned = self.returned_by_put(data)
                except Exception:
                    continue
                self.fail(f"i32: result {data} returned as {returned!r}")

    # No service of the fixtures has a scalar of an unsigned type, so this case is put to the check
    # that the generated wiring calls.
    def test_a_fraction_below_zero_is_outside_an_unsigned_type(self):
        with self.assertRaises(ValidationError):
            int_in_range("u08", -0.5)
        self.assertEqual((float, 254.5), (type(int_in_range("u08", 254.5)), int_in_range("u08", 254.5)))


if __name__ == "__main__":
    unittest.main()
