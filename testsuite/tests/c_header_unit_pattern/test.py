"""
Check that unit selection patterns designating only C headers are reported.

Headers are not units: their code is assessed as part of the units that
include them, so naming a header in --units, --excluded-units or the
corresponding Coverage attributes has no effect on the analysis. gnatcov used
to accept such patterns silently.
"""

from SCOV.minicheck import (
    CovReport,
    build_run_and_coverage,
    check_xcov_reports,
)
from SUITE.context import thistest
from SUITE.cutils import Wdir, contents_of
from SUITE.gprutils import GPRswitches, gprcov_for
from SUITE.tutils import gprfor


TOLERATED_MESSAGES = r"no unit |\(only headers\)"


def check(
    name: str,
    expected_warnings: list[str],
    expected_reports: CovReport,
    units: list[str] | None = None,
    excluded_units: list[str] | None = None,
    gpr_extra: str = "",
) -> None:
    thistest.log(f"== {name} ==")
    wd = Wdir(f"tmp_{name}")
    build_run_and_coverage(
        gprsw=GPRswitches(
            root_project=gprfor(
                mains=["main.c"], srcdirs=[".."], langs=["C"], extra=gpr_extra
            ),
            units=units,
            excluded_units=excluded_units,
        ),
        covlevel="stmt",
        mains=["main"],
        extra_coverage_args=["-axcov", "--output-dir=xcov"],
        tolerate_instrument_messages=TOLERATED_MESSAGES,
        tolerate_coverage_messages=TOLERATED_MESSAGES,
    )
    thistest.fail_if_not_equal(
        f"[{name}] gnatcov coverage warnings",
        "\n".join(expected_warnings),
        "\n".join(
            sorted(
                line.rstrip()
                for line in contents_of("coverage.log").splitlines()
                if line.startswith("warning: ")
            )
        ),
    )
    check_xcov_reports("xcov", expected_reports)
    wd.to_homedir()


main_report = {"main.c.xcov": {"+": {6, 7}}}
all_reports = {
    **main_report,
    "foo.c.xcov": {"+": {6}},
    "foo.h.xcov": {"+": {4}},
}

check(
    "units_switch",
    [
        "warning: foo.h (from --units) does not designate the main file of"
        " any compilation unit in the projects of interest (only headers)"
    ],
    main_report,
    units=["main.c", "foo.h"],
)
check(
    "excluded_units_switch",
    [
        "warning: foo.h (from --excluded-units) does not designate the main"
        " file of any compilation unit in the projects of interest (only"
        " headers)"
    ],
    all_reports,
    excluded_units=["foo.h"],
)
check(
    "units_attr",
    [
        "warning: foo.h (coverage.units attribute) does not designate the"
        " main file of any compilation unit in project gen (only headers)"
    ],
    main_report,
    gpr_extra=gprcov_for(units_in=["main.c", "foo.h"]),
)
check(
    "excluded_units_attr",
    [
        "warning: foo.h (coverage.excluded_units attribute) does not"
        " designate the main file of any compilation unit in project gen"
        " (only headers)"
    ],
    all_reports,
    gpr_extra=gprcov_for(units_out=["foo.h"]),
)

# A glob matching only headers gets the same warning
check(
    "header_glob_switch",
    [
        "warning: *.h (from --units) does not designate the main file of"
        " any compilation unit in the projects of interest (only headers)"
    ],
    main_report,
    units=["main.c", "*.h"],
)

# A pattern matching nothing at all keeps the generic warning
check(
    "no_match_switch",
    ["warning: no unit bar.c (from --units) in the projects of interest"],
    main_report,
    units=["main.c", "bar.c"],
)

# A pattern that also matches a unit is used, so it must not be reported
check(
    "glob_switch",
    [],
    {"foo.c.xcov": {"+": {6}}, "foo.h.xcov": {"+": {4}}},
    units=["foo*"],
)

thistest.result()
