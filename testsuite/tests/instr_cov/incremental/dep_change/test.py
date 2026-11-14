"""
Check that gnacov reinstruments the source when a dependency changes.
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
cp("../main.adb", ".")
cp("../pkg.adb", ".")
cp("../pkg.ads", ".")

# Create a projec
root_prj = gprfor(srcdirs=["."], mains=["main.adb"])
# The first instrumentation command should instrument all of the files
thistest.log("Instrument before editing pkg.ads")
xcov_instrument(
    gprsw=GPRswitches(root_project=root_prj),
    covlevel="stmt",
    out="initial-instrument.out",
    quiet=False,
)
check_instrumented_sources("initial-instrument.out", ["main.adb", "pkg.adb"])

# Make a file modification
with open("pkg.ads", "a") as f:
    f.write("\n")

# Check that gnatcov reinstruments both the main and pkg units
thistest.log("Instrument after editing pkg.ads")
xcov_instrument(
    gprsw=GPRswitches(root_project=root_prj),
    covlevel="stmt",
    out="instrument.out",
    quiet=False,
)

check_instrumented_sources("instrument.out", ["main.adb", "pkg.adb"])

thistest.result()
