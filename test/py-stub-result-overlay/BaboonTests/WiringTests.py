import unittest
from operator import attrgetter

from BaboonTests.custom_containers import ResultOk, ResultErr, ResultServiceRt
from BaboonTests.wiring_cases import WiringCases


class ResultWiringTests(WiringCases, unittest.TestCase):

    rt = ResultServiceRt()
    ok = ResultOk
    err = ResultErr
    error_of = attrgetter("error")


if __name__ == "__main__":
    unittest.main()
