"""
Check that gnatcov only reinstruments the modified source.
"""

from e3.fs import cp

from SCOV.instr import check_instrumented_sources
from SCOV.minicheck import xcov_instrument
from SUITE.context import thistest
from SUITE.cutils import Wdir
from SUITE.tutils import gprfor
from SUITE.gprutils import GPRswitches

tmp = Wdir("tmp_")

# Copy the sources as we will modify them
cp("../pkg.adb", ".")
cp("../pkg.ads", ".")
cp("../main.adb", ".")

# Create a project
root_prj = gprfor(srcdirs=["."], mains=["main.adb"])

# The first instrumentation command should instrument both units
thistest.log("Instrument before editing pkg.adb")
xcov_instrument(
    gprsw=GPRswitches(root_project=root_prj),
    covlevel="stmt",
    out="initial-instrument.out",
    quiet=False,
)
check_instrumented_sources("initial-instrument.out", ["main.adb", "pkg.adb"])

# Make a file modification
with open("pkg.adb", "a") as f:
    f.write("\n")

# Check that gnatcov only instruments the Pkg unit
thistest.log("Instrument after editing pkg.adb")
xcov_instrument(
    gprsw=GPRswitches(root_project=root_prj),
    covlevel="stmt",
    out="instrument.out",
    quiet=False,
)

check_instrumented_sources("instrument.out", ["pkg.adb"])

thistest.result()
