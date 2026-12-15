"""
Regression test for a declaration in the init-statement of a C++20 range-for
loop. The instrumented loop must keep the declared reference in scope and
report full statement coverage.
"""

from SCOV.minicheck import build_run_and_coverage, check_xcov_reports
from SUITE.context import thistest
from SUITE.gprutils import GPRswitches
from SUITE.tutils import gprfor

build_run_and_coverage(
    gprsw=GPRswitches(root_project=gprfor(mains=["main.cpp"])),
    covlevel="stmt",
    mains=["main"],
    extra_instr_args=["--c++-opts=-std=c++20"],
    extra_gprbuild_cargs=["-cargs:C++", "-std=c++20"],
    extra_coverage_args=["-axcov", "--output-dir=xcov"],
    trace_mode="src",
)

check_xcov_reports("xcov", {"main.cpp.xcov": {"+": {4, 5, 6, 7, 8}}})
thistest.result()
