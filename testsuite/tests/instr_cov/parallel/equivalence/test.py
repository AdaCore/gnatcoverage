"""
Check that serial and single-job subprocess instrumentation produce the same
mixed-language coverage reports, including shared header coverage.
"""

from SCOV.minicheck import build_run_and_coverage, check_xcov_reports
from SUITE.context import thistest
from SUITE.cutils import Wdir
from SUITE.gprutils import GPRswitches
from SUITE.tutils import gprfor


wd = Wdir()

for mode, args in (
    ("serial", ["-j1"]),
    ("subprocess", ["-j1", "--force-parallelism"]),
):
    wd.to_subdir(f"tmp_{mode}")
    thistest.log(f"== {mode} ==")
    build_run_and_coverage(
        gprsw=GPRswitches(
            root_project=gprfor(mains=["main.adb"], srcdirs=[".."])
        ),
        covlevel="stmt+mcdc",
        mains=["main"],
        extra_instr_args=args,
        extra_coverage_args=["-axcov"],
    )
    check_xcov_reports(
        "obj",
        {
            "main.adb.xcov": {"!": {10}, "+": {11}, "-": {13}},
            "c_check.c.xcov": {"+": {6}},
            "cpp_check.cpp.xcov": {"+": {6}},
            "check.h.xcov": {"+": {7, 8, 10}},
        },
    )

thistest.result()
