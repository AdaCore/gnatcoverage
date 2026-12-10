"""Check SID cleanup and reuse when libraries share output directories."""

from pathlib import Path

from SCOV.instr import check_instrumented_sources, xcov_instrument
from SUITE.context import thistest
from SUITE.cutils import Wdir
from SUITE.gprutils import GPRswitches
from SUITE.tutils import gprfor


Wdir("tmp_")


def library(name: str, units: list[str]) -> GPRswitches:
    src = Path(name)
    src.mkdir()
    for unit in units:
        (src / f"{unit}.ads").write_text(
            f"package {unit} is X : Integer := 1; end {unit};\n"
        )
    return GPRswitches(
        root_project=gprfor(
            prjid=name,
            mains=[],
            srcdirs=[name],
            objdir="obj",
            langs=["Ada"],
            extra=f"""
                for Library_Name use "{name}";
                for Library_Dir use "lib";
                for Library_ALI_Dir use "ali_{name}";
            """,
        )
    )


def instrument(project: GPRswitches) -> None:
    xcov_instrument(gprsw=project, covlevel="stmt", quiet=False)


def check_sids(*units: str) -> None:
    for directory in ("obj", "lib"):
        thistest.fail_if_not_equal(
            f"SIDs in {directory}",
            sorted(f"{unit}.sid" for unit in units),
            sorted(p.name for p in Path(directory).glob("*.sid")),
        )


# Both the object and library directories should contain SIDs for all units.
left = library("left", ["one", "two"])
right = library("right", ["three"])
instrument(left)
instrument(right)
check_sids("one", "two", "three")

# A second run on left should reuse both units.
instrument(left)
check_instrumented_sources("instrument.log", [])
check_sids("one", "two", "three")

# Selecting only one in left should remove two.sid and preserve three.sid
# from right.
xcov_instrument(gprsw=left, covlevel="stmt", extra_args=["--units=one"])
check_sids("one", "three")

thistest.result()
