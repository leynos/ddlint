# Architectural decision record (ADR) 0009: Migrate the CLI configuration spine to OrthoConfig v0.12.0

## Status

Accepted on 2026-12-02. The `ddlint-cli` application moves from `ortho_config`
v0.11.0 to v0.12.0 while preserving the ADR-0008 boundary and user-visible
configuration contract.

## Date

2026-12-02.

## Context and problem statement

The CLI configuration spine adopted OrthoConfig v0.10.0 under ADR-0008.
Dependabot pull request #474 moved the requirement to v0.11.0 without
refreshing the imported guides or recording a decision. Issue #498 requires the
published v0.12.0 release. That release contains breaking changes relevant to
this application: explicit selectors fail closed, nested environment siblings
deep-merge and scalar/object conflicts are rejected, typed subcommand loaders
require `RequiredConfigSchema`, documentation metadata literals changed, roff
helpers were renamed, and `extends` chains are bounded at 64 files. The
application uses nested environment variables, explicit selectors, and
`extends`. It does not use typed subcommand loaders, generated documentation,
metadata literals, roff helpers, profiles, localization, or an injected working
directory.

## Decision drivers

- Keep the ADR-0008 boundary: OrthoConfig remains confined to `ddlint-cli`, and
  the reusable `ddlint` library keeps its dependency graph.
- Preserve the configuration, CLI, localization, and generated-output contracts
  that users and tests observe.
- Use only published v0.12.0 APIs with default features enabled.
- Keep the Rust floor at 1.89.0, which the pinned nightly satisfies.
- Record byte-preserved provenance for the imported v0.12.0 guides.

## Options considered

- Remain on v0.11.0. This avoids work but declines the required upgrade and
  leaves the application on the older selector and environment merge behaviour.
- Upgrade without new tests. This accepts the dependency bump but leaves the
  breaking changes that this application actually uses unverified.
- Upgrade with targeted regression tests and documentation provenance. This is
  the chosen option: it proves the used behaviour and records the source.

## Decision outcome / proposed direction

Set `ortho_config = "0.12.0"` in `cli/Cargo.toml` with default features
enabled, and update the locked graph with targeted Cargo updates so exactly one
version of each OrthoConfig package resolves. Preserve every existing derive
attribute and application contract, including
`explicit_mode = "required_exclusive"`, the `DDLINT_` prefix, the `[cmds.lint]`
namespace, TOML-only loading, first-wins automatic discovery, JSON-array
`ignore_patterns` values, unknown-field and unknown-rule rejection, and the
placeholder binary's output, streams, and exit status.

Add regression tests for nested environment sibling merging, scalar/object
conflict rejection, an invalid explicit selector failing despite a valid
automatic candidate, an empty selector selecting nothing, and the `extends`
depth limit. Do not adopt profiles, stacked scopes, per-field environment
parsers, structured-output metadata, Fluent isolation, or
`cargo-orthohelp`-generated artefacts.

## Consequences

- `ddlint-cli` carries OrthoConfig v0.12.0; the root library is unchanged; the
  Rust floor remains 1.89.0.
- The imported user's guide tracks v0.12.0, the v0.10.0 bytes are retained under
  a versioned historical name, and the provenance file records both.
- Explicit selector failures are stricter and covered by a regression test.
- Chains deeper than 64 files fail with `ExtendsDepthExceeded` instead of
  walking without a bound.
- On Windows, a drive-relative `extends` value is rejected instead of being
  resolved against process state; relative and absolute parents are unchanged.
- No user-visible CLI output or exit-status contract changes.

## Verification

Focused CLI tests, the workspace gates, `cargo tree` and metadata evidence, and
SHA-256 checks of the imported guides demonstrate the migration. The execution
record is
[the issue 498 ExecPlan](../execplans/issue-498-migrate-from-ortho-config-v0-11-0-to-v0-12-0.md).
