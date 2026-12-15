"""
The compiler writes a dependency rule for wrong.o instead of main.o, so gnatcov
cannot tell which headers main.c depends on. Instrumenting main.c should still
succeed.

Running the same command again should instrument main.c again, since a
header could have changed. Check this for both serial, and subprocess mode.
"""

from SCOV.instr import check_instrumented_sources, xcov_instrument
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
    gprsw = GPRswitches(root_project=gprfor(mains=["main.c"], srcdirs=[".."]))
    for run in ("initial", "unchanged"):
        out = f"{run}.log"
        thistest.log(f"== {mode}:{run} ==")
        xcov_instrument(
            gprsw=gprsw,
            covlevel="stmt",
            # Use a mismatched object name so GPR2 rejects the rule.
            extra_args=args + ["--c-opts=-MT,wrong.o"],
            gpr_obj_dir="obj",
            quiet=False,
            out=out,
        )
        check_instrumented_sources(out, ["main.c"])

thistest.result()
