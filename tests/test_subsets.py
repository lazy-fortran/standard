#!/usr/bin/env python3
"""Small and Core are subsets of Fortran 2008 and 2023: a strict compiler accepts their examples."""

from __future__ import annotations

import shutil
import subprocess
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parent.parent
FIXTURES = ROOT / "tests" / "fixtures"
SOURCES = sorted((FIXTURES / "Small").glob("*.f90")) + sorted((FIXTURES / "Core").glob("*.f90"))


@pytest.mark.skipif(shutil.which("gfortran") is None, reason="gfortran not available")
@pytest.mark.parametrize("standard", ["f2008", "f2018", "f2023"])
@pytest.mark.parametrize("source", SOURCES, ids=lambda path: path.stem)
def test_is_standard_fortran(source: Path, standard: str, tmp_path: Path) -> None:
    command = ["gfortran", f"-std={standard}", "-pedantic", "-Wall", "-Werror", "-c", str(source)]
    result = subprocess.run(command, cwd=tmp_path, capture_output=True, text=True)
    assert result.returncode == 0, result.stderr


def test_example_of_small_is_the_fixture() -> None:
    text = (ROOT / "docs" / "small.md").read_text()
    example = text.split("```fortran\n")[1].split("```")[0]
    assert example == (FIXTURES / "Small" / "count_lines.f90").read_text()
