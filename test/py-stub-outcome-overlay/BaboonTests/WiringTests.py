import unittest
from operator import attrgetter

from BaboonTests.custom_containers import OutcomeSuccess, OutcomeFailure, OutcomeServiceRt
from BaboonTests.wiring_cases import WiringCases


class OutcomeWiringTests(WiringCases, unittest.TestCase):

    rt = OutcomeServiceRt()
    ok = OutcomeSuccess
    err = OutcomeFailure
    error_of = attrgetter("error")


if __name__ == "__main__":
    unittest.main()
