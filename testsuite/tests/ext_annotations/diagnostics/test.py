"""
Test that gnatcov emits the expected diagnostics when loading external
annotations with unknown kinds or ill-formed payloads. In subprocess mode,
only the parent should report these warnings, so both modes must match the
same baseline.
"""

from e3.testsuite.driver.diff import Substitute

from SCOV.instr import xcov_instrument
from SUITE.context import thistest
from SUITE.cutils import Wdir
from SUITE.gprutils import GPRswitches
from SUITE.tutils import gprfor

tmp = Wdir()
refiners = thistest.report_output_refiners() + [Substitute("\\", "/")]
annotations = [
    "--external-annotations=../buffers.toml",
    "--external-annotations=../exemptions.toml",
    "--external-annotations=../load_fail.toml",
    "--external-annotations=../cov_off.toml",
]

for mode, mode_args in (
    ("serial", ["-j1"]),
    ("subprocess", ["-j1", "--force-parallelism"]),
):
    tmp.to_subdir(f"tmp_{mode}")
    gprsw = GPRswitches(
        root_project=gprfor(mains=["main.adb"], srcdirs=[".."])
    )

    thistest.log(f"== {mode} ==")
    xcov_instrument(
        gprsw=gprsw,
        covlevel="stmt",
        dump_trigger="manual",
        extra_args=mode_args + annotations,
        tolerate_messages=".*",
    )
    thistest.fail_if_diff(
        baseline_file="../expected.txt",
        actual_file="instrument.log",
        failure_message=f"{mode}: annotation diagnostics",
        output_refiners=refiners,
    )

thistest.result()
