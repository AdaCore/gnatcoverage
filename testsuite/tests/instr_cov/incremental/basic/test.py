"""
Check that when running gnatcov instrument two times, gnatcov does not
reinstrument any file.
"""

from SCOV.instr import check_instrumented_sources
from SCOV.minicheck import xcov_instrument
from SUITE.context import thistest
from SUITE.cutils import Wdir
from SUITE.tutils import gprfor
from SUITE.gprutils import GPRswitches

tmp = Wdir("tmp_")

# Create a project
root_prj = gprfor(srcdirs=[".."], mains=["main.adb"])

# The first instrumentation command instruments all the files
thistest.log("Initial instrumentation")
xcov_instrument(
    gprsw=GPRswitches(root_project=root_prj),
    covlevel="stmt",
    out="initial-instrument.out",
    quiet=False,
)
check_instrumented_sources("initial-instrument.out", ["main.adb"])

# Check that gnatcov does not instrument anything on reinvocation
thistest.log("Instrument again without changes")
xcov_instrument(
    gprsw=GPRswitches(root_project=root_prj),
    covlevel="stmt",
    out="instrument.out",
    quiet=False,
)

check_instrumented_sources("instrument.out", [])

thistest.result()
