"""
Ensure that text looking like line directives in comments and literals must
survive preprocessing postprocessing without changing presumed locations.
Still check that real redundant markers must still be removed.
"""

from SCOV.minicheck import build_run_and_coverage, check_xcov_reports
from SUITE.context import thistest
from SUITE.cutils import Wdir
from SUITE.gprutils import GPRswitches
from SUITE.tutils import gprfor


for source, expected_cov in (
    ("comments.c", {"+": {4, 5, 6, 7}}),
    ("literals.cpp", {"+": {34, 35, 36}}),
):
    thistest.log(f"============= {source} ===============")
    wd = Wdir("tmp_" + source.split(".")[0])
    build_run_and_coverage(
        gprsw=GPRswitches(
            gprfor(
                srcdirs=[".."],
                mains=[source],
                # The following is needed to ensure utf8 raw strings can be
                # assigned to a char * (instead of char8_t *).
                compiler_extra='for Default_Switches ("C++")'
                ' use ("-std=c++14");',
            ),
            units=[source],
        ),
        covlevel="stmt",
        mains=[source.split(".")[0]],
        extra_coverage_args=["-axcov"],
    )
    check_xcov_reports("obj", {f"{source}.xcov": expected_cov})
    wd.to_homedir()

thistest.result()
