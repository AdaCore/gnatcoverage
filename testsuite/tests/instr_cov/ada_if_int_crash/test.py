"""
Check that the Ada instrumenter does not crash on IF conditions that are static
but have the wrong type.
"""

from SCOV.instr import xcov_instrument
from SUITE.context import thistest
from SUITE.cutils import Wdir
from SUITE.gprutils import GPRswitches
from SUITE.tutils import contents_of, gprfor

tmp = Wdir("tmp_")

xcov_instrument(
    gprsw=GPRswitches(root_project=gprfor(srcdirs=[".."], mains=["main.adb"])),
    covlevel="stmt+decision",
    register_failure=False,
)
thistest.fail_if_not_equal(
    "'gnatcov instrument' output",
    "*** main.adb:3:7: warning: boolean expected, got <Eval_Result INT 1>",
    contents_of("instrument.log").strip(),
)

thistest.result()
