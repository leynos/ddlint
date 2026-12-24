"""Exercise Vale acronym synchronisation through its command-line entry point."""

from pathlib import Path
import shutil
import subprocess
import sys


def test_vocabulary_changes_fail_check_until_regenerated(tmp_path: Path) -> None:
    """The command detects vocabulary drift and refreshes only generated data."""
    root = Path(__file__).resolve().parents[2]
    local_script = tmp_path / "scripts/sync_vale_acronyms.py"
    local_script.parent.mkdir()
    shutil.copyfile(root / "scripts/sync_vale_acronyms.py", local_script)

    vocabulary = tmp_path / ".vale/Vocab/concordat/accept.txt"
    vocabulary.parent.mkdir(parents=True)
    vocabulary.write_text("# Canonical vocabulary\nXYZ\nAPI\nAPIs\n", encoding="utf-8")

    rule = tmp_path / ".vale/styles/config/scripts/AcronymsFirstUse.tengo"
    rule.parent.mkdir(parents=True)
    rule.write_text(
        "before\n"
        "// BEGIN GENERATED ACRONYM LIST\n"
        'allowed_words := ""\n'
        "// END GENERATED ACRONYM LIST\n"
        "after\n",
        encoding="utf-8",
    )
    original = rule.read_text(encoding="utf-8")
    command = [sys.executable, str(local_script)]

    result = subprocess.run([*command, "--check"], check=False, capture_output=True, text=True)
    assert result.returncode == 1, result.stderr
    assert rule.read_text(encoding="utf-8") == original

    subprocess.run(command, check=True)
    assert rule.read_text(encoding="utf-8") == original.replace('""', '"API XYZ "')
    subprocess.run([*command, "--check"], check=True)
