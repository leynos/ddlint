# Function parsing design

This document has been merged into the consolidated parser implementation notes.

Sunset notice: this pointer file will be removed after 31 March 2026.

Use:

- `docs/parser-implementation-notes.md` for shared parse-utility behaviour,
  delimiter tracking, and declaration parsing invariants.
- `docs/differential-datalog-parser-syntax-spec-updated.md` for normative
  grammar constraints.

Historical function parsing design details are archived in:

- `docs/archive/function-parsing-design.md`

Token-level delimiter diagnostics enter the parameter and type-expression error
lists through `TokenParseContext::push_error`. Parameter parsing uses that
route for unexpected closing delimiters after a parameter list. The context
preserves the encountered token kind and byte span.
