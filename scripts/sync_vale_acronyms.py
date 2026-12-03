"""Synchronise the Vale acronym rule with the canonical vocabulary."""

from __future__ import annotations

import argparse
from pathlib import Path
import re
import textwrap


ROOT = Path(__file__).resolve().parents[1]
VOCABULARY = ROOT / ".vale/Vocab/concordat/accept.txt"
RULE = ROOT / ".vale/styles/config/scripts/AcronymsFirstUse.tengo"
START = "// BEGIN GENERATED ACRONYM LIST\n"
END = "// END GENERATED ACRONYM LIST"


def render_word_list(vocabulary: str) -> str:
    """Render the uppercase acronyms recognised by the rule's byte scanner.

    For example, `API` is included, and the separately listed plural `APIs`
    is omitted because the rule uses the base spelling for plural lookups.
    """
    words = sorted({
        word
        for line in vocabulary.splitlines()
        if re.fullmatch(r"[A-Z][A-Z0-9]+", word := line.strip())
    })
    lines = textwrap.wrap(" ".join(words), width=100)
    chunks = [f'"{line} "' for line in lines] or ['""']
    return "allowed_words := " + " +\n  ".join(chunks) + "\n"


def main() -> int:
    """Refresh the generated region, or fail in check mode if it has drifted."""
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--check", action="store_true", help="check without writing")
    options = parser.parse_args()

    original = RULE.read_text(encoding="utf-8")
    before, start, rest = original.partition(START)
    _, end, after = rest.partition(END)
    if not start or not end:
        parser.error(f"generated region is missing in {RULE.relative_to(ROOT)}")

    rendered = before + START + render_word_list(VOCABULARY.read_text(encoding="utf-8")) + END + after
    if original == rendered:
        return 0
    if options.check:
        parser.exit(1, "Vale acronym list differs from accept.txt. Run make sync-vale-acronyms.\n")
    RULE.write_text(rendered, encoding="utf-8")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
