"""
Check how GNATcoverage applies GPR compiler switches for C and C++.

File-specific switches override language defaults set through Switches or
Default_Switches. Required_Switches apply even when neither is set.
GNATcoverage must apply Leading_Required_Switches before file-specific
switches and Trailing_Required_Switches after them.
"""

from SCOV.minicheck import xcov
from SUITE.context import thistest
from SUITE.cutils import Wdir
from SUITE.tutils import gprfor

tmp = Wdir("tmp_")

# Some automatic dump triggers (ravenscar-task-termination) are not available
# for all languages: instrumenting a C/C++ project with the default dump
# trigger in some configurations yields a warning. Explicitly ask for a dump
# trigger that is always supported to avoid this warning.
xcov_args = ["instrument", "--level=stmt", "--dump-trigger=main-end"]


def check_lang(lang: str, file_ext: str) -> None:
    def gprfor_wrapper(prjid: str, compiler_extra: str) -> str:
        return gprfor(
            prjid=prjid,
            srcdirs=[f"../src-{lang}"],
            mains=[f"main.{file_ext}"],
            compiler_extra=compiler_extra,
        )

    # Required_Switches must apply even when the project specifies neither
    # Switches nor Default_Switches.
    prj_required = gprfor_wrapper(
        prjid=f"required_switches_{file_ext}",
        compiler_extra=f'for Required_Switches ("{lang}") use ("-DA", "-DB");',
    )
    xcov(xcov_args + ["-P", prj_required])

    # Leading_Required_Switches must precede the file-specific switches
    # so that -UC cancels -DC. Trailing_Required_Switches must follow them
    # so that -DB overrides -UB.
    prj_order = gprfor_wrapper(
        prjid=f"required_switches_order_{file_ext}",
        compiler_extra=f"""
        for Leading_Required_Switches ("{lang}") use ("-DA", "-DC");
        for Switches ("main.{file_ext}") use ("-UC", "-UB");
        for Trailing_Required_Switches ("{lang}") use ("-DB");
        """,
    )
    xcov(xcov_args + ["-P", prj_order])

    # Default_Switches must apply when the project omits Switches.
    prj_lds = gprfor_wrapper(
        prjid=f"lang_default_switches_{file_ext}",
        compiler_extra=f"""
        for Default_Switches ("{lang}") use ("-DA", "-DB");
        """,
    )
    xcov(xcov_args + ["-P", prj_lds])

    # Switches indexed by language must also supply the language defaults.
    prj_ls = gprfor_wrapper(
        prjid=f"lang_switches_{file_ext}",
        compiler_extra=f"""
        for Switches ("{lang}") use ("-DA", "-DB");
        """,
    )
    xcov(xcov_args + ["-P", prj_ls])

    # File-specific Switches replace the language defaults. If GNATcoverage
    # also applied Switches or Default_Switches for the language, C would
    # remain defined.
    prj_fs = gprfor_wrapper(
        prjid=f"file_switches_{file_ext}",
        compiler_extra=f"""
        for Default_Switches ("{lang}") use ("-DC");
        for Switches ("{lang}") use ("-DC");
        for Switches ("main.{file_ext}") use ("-DA", "-DB");
        """,
    )
    xcov(xcov_args + ["-P", prj_fs])


check_lang("c", "c")
check_lang("c++", "cpp")

thistest.result()
