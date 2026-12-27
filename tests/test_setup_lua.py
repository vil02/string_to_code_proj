"""Tests for the Lua test harness."""

import general_utilities as gu
import setup_lua


def test_run_lua_code_checks_format_before_execution(tmp_path, mocker):
    """The generated source must pass StyLua before it is executed."""
    run = mocker.patch.object(gu, "subprocess_run_with_check")
    source = 'io.write("hello")\n'

    setup_lua.run_lua_code(source, tmp_path)

    filename = "tmp_file_0.lua"
    assert (tmp_path / filename).read_text(encoding="utf-8") == source
    assert [call.args[0] for call in run.call_args_list] == [
        ["stylua", "--check", filename],
        ["luacheck", filename],
        ["lua", filename],
    ]
    assert all(call.kwargs["cwd"] == str(tmp_path) for call in run.call_args_list)
