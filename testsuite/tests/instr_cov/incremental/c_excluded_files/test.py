"""
Check that gnatcov reinstruments a unit when instrumenting every part of the
unit after it has been partially instrumented (by using
--excluded-source-files).
"""

from SCOV.instr import check_instrumented_sources
from SCOV.minicheck import (
    build_run_and_coverage,
    check_xcov_reports,
    xcov_instrument,
)
from SUITE.context import thistest
from SUITE.cutils import Wdir
from SUITE.tutils import gprfor
from SUITE.gprutils import GPRswitches

tmp = Wdir("tmp_")

root_prj = gprfor(srcdirs=[".."], mains=["main.c"])

# The first instrumentation command instruments skips the instrumentation of
# the header file.
thistest.log("Instrument with pkg.h excluded")
xcov_instrument(
    gprsw=GPRswitches(root_project=root_prj),
    covlevel="stmt",
    extra_args=["--excluded-source-files=pkg.h"],
    out="initial-instrument.out",
    quiet=False,
)
check_instrumented_sources("initial-instrument.out", ["main.c", "pkg.c"])

# Then, instrument the header file and check that gnatcov reinstruments pkg.c.
# Also check coverage results for additional safety.
thistest.log("Instrument with pkg.h included")
build_run_and_coverage(
    gprsw=GPRswitches(root_project=root_prj),
    covlevel="stmt",
    mains=["main"],
    extra_coverage_args=["-axcov"],
    quiet=False,
)

check_instrumented_sources("instrument.log", ["pkg.c"])

check_xcov_reports(
    "obj",
    {
        "main.c.xcov": {"+": {8, 9}},
        "pkg.c.xcov": {"+": {6}},
        "pkg.h.xcov": {"+": {5}},
    },
)
thistest.result()
