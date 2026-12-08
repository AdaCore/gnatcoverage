"""
Check that gnatcov reinstruments a unit when instrumenting every part of the
unit after it has been partially instrumented (by using
--excluded-source-files).
"""

from e3.fs import cp

from SCOV.instr import check_instrumented_sources
from SCOV.minicheck import xcov_instrument
from SUITE.context import thistest
from SUITE.cutils import Wdir
from SUITE.tutils import gprfor
from SUITE.gprutils import GPRswitches

tmp = Wdir("tmp_")

# Copy the sources in the current directory
cp("../pkg.adb", ".")
cp("../pkg.ads", ".")
cp("../main.adb", ".")

root_prj = gprfor(srcdirs=["."], mains=["main.adb"])

# The first instrumentation command instruments the Pkg unit partially: the
# spec is not instrumented.
thistest.log("Instrument with pkg.ads excluded")
xcov_instrument(
    gprsw=GPRswitches(root_project=root_prj),
    covlevel="stmt",
    extra_args=["--excluded-source-files=pkg.ads"],
    out="initial-instrument.out",
    quiet=False,
)
check_instrumented_sources("initial-instrument.out", ["main.adb", "pkg.adb"])

# Now, do not pass --excluded-source-files: gnatcov should reinstrument the
# Pkg unit.
thistest.log("Instrument with pkg.ads included")
xcov_instrument(
    gprsw=GPRswitches(root_project=root_prj),
    covlevel="stmt",
    out="instrument.out",
    quiet=False,
)

check_instrumented_sources("instrument.out", ["pkg.adb"])

thistest.result()
