"""
Simple sanity checking test for the add-annotation, delete-annotation and
show-annotation commands.
"""

from SCOV.instr import check_instrumented_sources
from SCOV.minicheck import xcov, xcov_instrument
from SUITE.context import thistest
from SUITE.cutils import Wdir
from SUITE.gprutils import GPRswitches
from SUITE.tutils import gprfor

tmp = Wdir("tmp_")

annotation_file = "annotations.toml"

# Create a simple project to work on
gprsw = GPRswitches(
    root_project=gprfor(
        srcdirs=[".."],
        mains=["main.adb"],
        langs=["Ada", "C"],
    )
)

# Instrument without external annotations
thistest.log("Instrument without external annotations")
xcov_instrument(
    gprsw, covlevel="stmt+decision", out="initial-instrument.out", quiet=False
)
check_instrumented_sources("initial-instrument.out", ["main.adb", "foo.c"])

# Add an annotation file
xcov(
    [
        "add-annotation",
        "--kind=Exempt_On",
        "--justification",
        "whatever",
        "--location=13:4",
        f"--output={annotation_file}",
        "--annotation-id=exempt_on_1",
        "../main.adb",
    ]
    + gprsw.cov_switches,
    force_project_args=True,
)
xcov(
    [
        "add-annotation",
        "--kind=Exempt_Off",
        "--location=15:11",
        f"--external-annotations={annotation_file}",
        f"--output={annotation_file}",
        "--annotation-id=exempt_off_1",
        "../main.adb",
    ]
    + gprsw.cov_switches,
    force_project_args=True,
)

# Instrument with external annotations. GNATcoverage should reinstrument
# every file.
thistest.log("Instrument after adding external annotations")
xcov_instrument(
    gprsw,
    covlevel="stmt+decision",
    extra_args=[f"--external-annotations={annotation_file}"],
    out="instrument-with-switch.out",
    quiet=False,
)
check_instrumented_sources("instrument-with-switch.out", ["main.adb", "foo.c"])

# Delete the annotations and add a new one
xcov(
    [
        "delete-annotation",
        f"--external-annotations={annotation_file}",
        "--annotation-id=exempt_on_1",
        f"--output={annotation_file}",
    ],
)
xcov(
    [
        "delete-annotation",
        f"--external-annotations={annotation_file}",
        "--annotation-id=exempt_off_1",
        f"--output={annotation_file}",
    ],
)
xcov(
    [
        "add-annotation",
        "--kind=Exempt_Region",
        "--justification",
        "whatever",
        "--start-location=4:1",
        "--end-location=4:12",
        f"--output={annotation_file}",
        "--annotation-id=exempt_region_1",
        "../foo.c",
    ]
    + gprsw.cov_switches,
    force_project_args=True,
)
# Check that gnatcov instrument reinstruments the file
thistest.log("Instrument after changing external annotations")
xcov_instrument(
    gprsw,
    covlevel="stmt+decision",
    extra_args=[f"--external-annotations={annotation_file}"],
    out="instrument-with-annotations.out",
    quiet=False,
)
check_instrumented_sources(
    "instrument-with-annotations.out", ["main.adb", "foo.c"]
)
thistest.result()
