"""
Check that gnatcov does not reinstrument any unit when instrumenting
consecutively a project without any file modification.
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

# The first instrumentation command should instrument everything
thistest.log("Initial instrumentation")
xcov_instrument(
    gprsw=GPRswitches(root_project=root_prj),
    covlevel="stmt",
    out="initial-instrument.out",
    quiet=False,
)
check_instrumented_sources("initial-instrument.out", ["main.c", "pkg.c"])

# Then, the second instrumentation command should not instrument anything
thistest.log("Instrument again without changes")
build_run_and_coverage(
    gprsw=GPRswitches(root_project=root_prj),
    covlevel="stmt",
    mains=["main"],
    extra_coverage_args=["-axcov"],
    quiet=False,
)
check_instrumented_sources("instrument.log", [])

check_xcov_reports(
    "obj",
    {
        "main.c.xcov": {"+": {6, 7}},
        "pkg.c.xcov": {"+": {6}},
        "pkg.h.xcov": {"+": {5}},
    },
)
thistest.result()
