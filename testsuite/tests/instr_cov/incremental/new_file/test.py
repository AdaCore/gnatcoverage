"""
Check that gnatcov only instruments the new source when instrumenting again.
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

# Include units outside of Main's closure so that Pkg2 enters the analysis
# scope.
root_prj = gprfor(srcdirs=["."], mains=[])

# The first instrumentation command should instrument all of the files
thistest.log("Instrument before adding Pkg2")
xcov_instrument(
    gprsw=GPRswitches(root_project=root_prj),
    covlevel="stmt",
    out="initial-instrument.out",
    quiet=False,
)
check_instrumented_sources("initial-instrument.out", ["main.adb", "pkg.adb"])

# Add a new unit to the project
cp("../pkg2.ads", ".")
cp("../pkg2.adb", ".")

# Check that existing units stay cached when the new unit is added.
thistest.log("Instrument after adding Pkg2")
xcov_instrument(
    gprsw=GPRswitches(root_project=root_prj),
    covlevel="stmt",
    out="instrument.out",
    quiet=False,
)

check_instrumented_sources("instrument.out", ["pkg2.adb"])

thistest.result()
