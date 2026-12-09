"""
Check selective reinstrumentation in serial and subprocess modes.
"""

from e3.fs import cp

from SCOV.instr import check_instrumented_sources, xcov_instrument
from SUITE.context import thistest
from SUITE.cutils import Wdir
from SUITE.gprutils import GPRswitches
from SUITE.tutils import gprfor


def check(
    gprsw: GPRswitches,
    mode: str,
    mode_args: list[str],
    label: str,
    expected: set[str],
    covlevel: str = "stmt",
) -> None:
    thistest.log(f"== {mode}:{label} ==")
    out = f"{label}.log"
    xcov_instrument(
        gprsw=gprsw,
        covlevel=covlevel,
        extra_args=mode_args,
        quiet=False,
        out=out,
    )
    check_instrumented_sources(out, expected)


wd = Wdir()
all_sources = {"main.adb", "pkg.adb", "foo.c", "bar.cpp", "unrelated.c"}
for mode, mode_args in (
    ("serial", ["-j1"]),
    ("subprocess", ["-j1", "--force-parallelism"]),
):
    wd.to_subdir(f"tmp_{mode}")
    cp("../src", ".", recursive=True)
    gprsw = GPRswitches(
        root_project=gprfor(mains=["main.adb"], srcdirs=["src"])
    )

    # Check that the first instrumentation command instruments all the sources
    check(gprsw, mode, mode_args, "initial", all_sources)

    # Check that reinstrumenting without any file modification does not
    # reinstrument any file.
    check(gprsw, mode, mode_args, "unchanged", set())

    # Check that modifying a file triggers reinstrumentation of all the
    # compilation units depending on it.
    for filename, expected in (
        ("pkg.adb", {"pkg.adb"}),
        ("pkg.ads", {"main.adb", "pkg.adb"}),
        ("shared.h", {"foo.c", "bar.cpp"}),
    ):
        with open(f"src/{filename}", "a") as f:
            f.write("\n")
        check(gprsw, mode, mode_args, f"change-{filename}", expected)
        check(gprsw, mode, mode_args, f"unchanged-{filename}", set())

    # Check that changing the coverage level triggers reinstrumentation of all
    # sources.
    check(gprsw, mode, mode_args, "coverage-level", all_sources, "stmt+mcdc")
    check(gprsw, mode, mode_args, "unchanged-level", set(), "stmt+mcdc")

thistest.result()
