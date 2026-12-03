# OrthoConfig v0.12.0 imported-guide notes

The OrthoConfig v0.12.0 user's guide and migration guide in this repository are
byte-preserved imports. Their relative links and examples assume the upstream
OrthoConfig repository layout, so a few of them do not resolve to the intended
content here. This page supplies the reader-facing corrections without changing
the imported bytes. The source identities and checksums are recorded in
[the provenance record](./ortho-config-provenance.md).

## Developer's guide links

The imported user's guide links `developers-guide.md` for its source-checkout
prerequisites and for the manual requirement-schema contract. In this
repository those relative links resolve to the ddlint developer's guide. The
local routing sections at the same anchors link to the immutable upstream
contracts:

- [OrthoConfig development build
  standard](https://github.com/leynos/ortho-config/blob/00d273c3bf3fa0b8009195c67be354df907c4a41/docs/developers-guide.md#development-build-standard).
- [The manual requirement-schema
  contract](https://github.com/leynos/ortho-config/blob/00d273c3bf3fa0b8009195c67be354df907c4a41/docs/developers-guide.md#the-manual-requirement-schema-contract).

## Changelog links

The imported user's guide links `../CHANGELOG.md` for the `renderer` metadata
field. That relative link resolves to ddlint's changelog, which begins with a
note pointing to the immutable
[OrthoConfig changelog](https://github.com/leynos/ortho-config/blob/00d273c3bf3fa0b8009195c67be354df907c4a41/CHANGELOG.md).
The `renderer` field is the v0.11 documentation-IR and `AgentCommand` metadata
field described there.

## README documentation-generator link

The imported user's guide links
`../README.md#install-the-documentation-generator`. That relative link does not
resolve to the intended content in this repository; ddlint's README is not
OrthoConfig's and has no matching section. OrthoConfig's installation
instructions are at the immutable
[upstream README](https://github.com/leynos/ortho-config/blob/00d273c3bf3fa0b8009195c67be354df907c4a41/README.md#install-the-documentation-generator).

## cargo-orthohelp API and design links

The imported guide links `cargo-orthohelp-api-guide.md#structured-output-rule`
and `cargo-orthohelp-design.md`. The local compatibility pages route to the
immutable v0.12.0 sources for the current guide and to the v0.10.0 sources for
the historical guide, and the API page exposes the `structured-output-rule`
anchor used here.

## Cargo policy example

The agent-native policy example near the end of the imported user's guide is a
complete `Cargo.toml` fragment. When adding it to an existing manifest, merge
the `[package.metadata.ortho_config.policy]` entries into the existing
`[package]` table. Do not append a second `[package]` table, and do not replace
the package's own `version`.

## Migration-guide user-guide links

The byte-preserved v0.12.0 migration guide keeps upstream-relative
`users-guide.md` links. Use
[the compatibility wrapper](./v0-12-0-migration-guide.md) for locally resolved
links, or read the
[immutable upstream source](https://github.com/leynos/ortho-config/blob/00d273c3bf3fa0b8009195c67be354df907c4a41/docs/v0-12-0-migration-guide.md).
