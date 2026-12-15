"""
Check reuse of shared Ada instrumentation across preprocessing changes.
Cover file-specific configurations, the default, and compiler definitions.
"""

from SCOV.instr import check_instrumented_sources
from SCOV.minicheck import xcov_instrument
from SUITE.context import thistest
from SUITE.cutils import Wdir, text_to_file
from SUITE.gprutils import GPRswitches
from SUITE.tutils import gprfor


tmp = Wdir()
all_sources = ["pkg.adb", "test2.adb"]


def shared_project(compiler_extra: str = "") -> str:
    return gprfor(
        prjid="shared",
        mains=[],
        srcdirs=["../shared"],
        objdir="obj_shared",
        compiler_extra=compiler_extra,
    )


for parallel in (False, True):
    thistest.log(f"== {parallel=} ==")
    tmp.to_subdir("tmp_parallel" if parallel else "tmp_serial")
    extra_args = ["--force-parallelism"] if parallel else []
    shared = shared_project()
    for i in (1, 2):
        thistest.log(f"Create preprocessing data: test{i}")
        text_to_file(
            f'"test{i}.adb" -DVALUE=value{i}\n', filename=f"prep{i}.txt"
        )
    projects = [
        GPRswitches(
            root_project=gprfor(
                prjid=f"test{i}",
                mains=[f"test{i}.adb"],
                srcdirs=[f"../test{i}"],
                objdir=f"obj_test{i}",
                deps=[shared],
                compiler_extra=(
                    f'for Switches ("test{i}.adb") use '
                    '("-gnatep=" & Project\'Project_Dir & '
                    f'"prep{i}.txt");'
                ),
            )
        )
        for i in (1, 2)
    ]

    # Different settings for the mains must not prevent sharing Pkg's
    # instrumentation between the two root projects.
    for i, project in enumerate(projects, 1):
        thistest.log(f"Initial instrumentation: test{i}")
        xcov_instrument(
            project, covlevel="stmt", extra_args=extra_args, quiet=False
        )
        check_instrumented_sources(
            "instrument.log",
            ["pkg.adb", "test1.adb"] if i == 1 else ["test2.adb"],
        )

    # Body settings affect Pkg, while spec settings also affect its callers.
    definitions = {"test2.adb": "-DVALUE=value2"}
    for source, options, expected_sources in (
        ("test2.adb", "-DVALUE=value3", ["test2.adb"]),
        ("pkg.adb", "-DVALUE=value1", ["pkg.adb"]),
        ("pkg.adb", "-DVALUE=value2", ["pkg.adb"]),
        ("pkg.ads", "-DA=one -DB=two", all_sources),
        ("pkg.ads", "-DB=two -DA=one", []),
        ("pkg.ads", "-DB=three -DA=one", all_sources),
    ):
        thistest.log(f"Preprocessing: {source=}, {options=}")
        definitions[source] = options
        text_to_file(
            "".join(
                f'"{filename}" {switches}\n'
                for filename, switches in definitions.items()
            ),
            filename="prep2.txt",
        )
        xcov_instrument(
            projects[-1], covlevel="stmt", extra_args=extra_args, quiet=False
        )
        check_instrumented_sources("instrument.log", expected_sources)

    # Only Pkg's spec and body use the default configuration. Keep the main's
    # configuration fixed so its re-instrumentation checks the spec dependency.
    for iteration, value in enumerate((1, 1, 2, 2)):
        thistest.log(f"Default preprocessing: {iteration=}, {value=}")
        text_to_file(
            f'* -DDEFAULT={value}\n"test2.adb" -DVALUE=value3\n',
            filename="prep2.txt",
        )
        xcov_instrument(
            projects[-1], covlevel="stmt", extra_args=extra_args, quiet=False
        )
        check_instrumented_sources(
            "instrument.log", all_sources if iteration in (0, 2) else []
        )

    # Command-line definitions must also invalidate instrumentation when
    # their values change. Repeating the same definition must reuse it.
    for iteration, (value, changed) in enumerate(
        ((1, True), (1, False), (2, True))
    ):
        thistest.log(f"Preprocessor definition: {iteration=}, {value=}")
        shared_project(
            f'for Switches ("pkg.adb") use ("-gnateDVALUE={value}");'
        )
        xcov_instrument(
            projects[-1],
            covlevel="stmt",
            extra_args=extra_args,
            quiet=False,
        )
        check_instrumented_sources(
            "instrument.log", all_sources if changed else []
        )

thistest.result()
