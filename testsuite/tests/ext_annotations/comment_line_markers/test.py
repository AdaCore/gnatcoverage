"""
Check that text that looks like a line directive but is located within
block comments or raw strings are not taken into account when remapping
external annotations.
"""

from SCOV.minicheck import build_run_and_coverage, check_xcov_reports
from SUITE.context import thistest
from SUITE.cutils import Wdir
from SUITE.gprutils import GPRswitches
from SUITE.tutils import gprfor


for name, expected_cov in (
    ("in_comment", {"-": {7, 9}, "+": {8}}),
    ("literal", {"-": {8, 10}, "+": {9}}),
    ("raw", {"-": {9, 11}, "+": {10}}),
):
    wd = Wdir("tmp_" + name)
    thistest.log(f"================= {name} ==================")
    build_run_and_coverage(
        gprsw=GPRswitches(
            gprfor(
                srcdirs=["../" + name],
                mains=["main.cpp"],
            )
        ),
        covlevel="stmt",
        dump_trigger="manual",
        manual_prj_name="gen",
        mains=["main"],
        extra_instr_args=[
            f"--external-annotations=../{name}/annotations.toml",
        ],
        extra_coverage_args=["-axcov"],
    )
    check_xcov_reports(
        "obj",
        {"main.cpp.xcov": expected_cov},
    )
    wd.to_homedir()

thistest.result()
