import pytest

from gcp_cli.table import format_table


def test_format_table_aligns_columns_without_padding_the_final_cell():
    rows = [("NAME", "ID", "STATUS"), ("api", "123", "OK")]
    assert format_table(rows) == "NAME  ID   STATUS\napi   123  OK"


def test_format_table_returns_an_empty_string_for_empty_input():
    assert format_table([]) == ""


def test_format_table_rejects_rows_with_too_few_or_too_many_columns():
    for row in [("api",), ("api", "123", "OK")]:
        with pytest.raises(ValueError):
            format_table([("NAME", "ID"), row])
