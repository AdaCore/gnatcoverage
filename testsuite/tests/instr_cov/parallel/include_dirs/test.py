"""
Check that subprocess instrumentation finds headers in other project source
directories, for both C and C++.
"""

from SCOV.minicheck import build_run_and_coverage, check_xcov_reports
from SUITE.context import thistest
from SUITE.cutils import Wdir
from SUITE.gprutils import GPRswitches
from SUITE.tutils import gprfor


wd = Wdir()

for lang, ext in (("C", "c"), ("C++", "cpp")):
    for mode, args in (
        ("serial", ["-j1"]),
        ("subprocess", ["-j1", "--force-parallelism"]),
    ):
        label = f"{ext}-{mode}"
        wd.to_subdir(f"tmp_{label}")
        gprsw = GPRswitches(
            root_project=gprfor(
                mains=[f"main.{ext}"],
                srcdirs=["..", "../include"],
                langs=[lang],
            )
        )
        thistest.log(f"== {label} ==")
        build_run_and_coverage(
            gprsw=gprsw,
            covlevel="stmt",
            mains=["main"],
            extra_instr_args=args,
            extra_coverage_args=["-axcov"],
        )
        check_xcov_reports(
            "obj",
            {f"main.{ext}.xcov": {"+": {6}}},
        )

thistest.result()
