"""Exercise the acronym rule through Vale when the executable is installed."""

from pathlib import Path
import json
import shutil
import subprocess

import pytest


@pytest.mark.parametrize(
    ("source", "expected"),
    [
        ("QZX — Quartz Zero Xenon. QZX recurs.", []),
        ("QZX—Quartz Zero Xenon. QZX recurs.", []),
        ("QZX — Équation Quartz. QZX recurs.", []),
        ("Quartz Zero Xenon (QZX). QZX recurs.", []),
        ("QZX —\n\nThe paragraph is about something else.", ["QZX"]),
        ("QZX — 123. QZX recurs.", ["QZX"]),
        ("QZX - Quartz Zero Xenon.", ["QZX"]),
        ("QZX’s — Quartz Zero Xenon.", ["QZX"]),
        ("`QZX — Quartz Zero Xenon`. QZX recurs.", ["QZX"]),
        ("QZX occurs before an expansion. QZX — Quartz Zero Xenon.", ["QZX"]),
    ],
)
def test_acronym_first_use(source: str, expected: list[str]) -> None:
    """Recognise expansions while retaining diagnostics for bare mentions."""
    vale = shutil.which("vale")
    if vale is None:
        pytest.skip("Vale executable unavailable")
    root = Path(__file__).resolve().parents[2]
    command = [
        vale,
        "--no-global",
        "--config=.vale.ini",
        "--output=JSON",
        '--filter=.Name == "concordat.AcronymsFirstUse"',
        "--no-exit",
        "--ext=.md",
    ]
    result = subprocess.run(
        command, cwd=root, input=source, capture_output=True, text=True, check=True
    )
    alerts = json.loads(result.stdout)
    matches = [alert["Match"] for entries in alerts.values() for alert in entries]
    assert matches == expected
