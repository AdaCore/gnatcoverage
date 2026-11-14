"""
Check that gnatcov reinstruments a file modified when it is not a unit of
interest, but contains the manual dump indications.
"""

from e3.fs import cp

from SCOV.instr import check_instrumented_sources
from SCOV.minicheck import xcov_instrument
from SUITE.context import thistest
from SUITE.cutils import Wdir
from SUITE.tutils import gprfor
from SUITE.gprutils import GPRswitches

tmp = Wdir("tmp_")

# Copy the sources as we will modify main.adb
cp("../pkg.adb", ".")
cp("../pkg.ads", ".")
cp("../main.adb", ".")

root_prj = gprfor(srcdirs=["."], mains=["main.adb"])

# First instrumentation: only Pkg is a unit of interest, but main gets
# processed for manual annotations replacement.
thistest.log("Instrument Pkg before editing the main")
xcov_instrument(
    gprsw=GPRswitches(root_project=root_prj),
    covlevel="stmt",
    dump_trigger="manual",
    extra_args=["--units=pkg"],
    out="initial-instrument.out",
    quiet=False,
)
check_instrumented_sources("initial-instrument.out", ["main.adb", "pkg.adb"])

# Modify main.adb (which is not a unit of interest).
with open("main.adb", "a") as f:
    f.write("\n")

# Second instrumentation: main should be re-processed even though it is not a
# unit of interest, because it holds the dump code.
thistest.log("Instrument Pkg after editing the main")
xcov_instrument(
    gprsw=GPRswitches(root_project=root_prj),
    covlevel="stmt",
    dump_trigger="manual",
    extra_args=["--units=pkg"],
    out="instrument.out",
    quiet=False,
)

check_instrumented_sources("instrument.out", ["main.adb"])

thistest.result()
