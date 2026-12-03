# OrthoConfig documentation provenance

The imported OrthoConfig documentation is retained byte-for-byte from the
published release tags. Each tag object and peeled commit was checked against
the upstream repository before import.

## Current import: v0.12.0

- Repository: <https://github.com/leynos/ortho-config>
- Tag: `v0.12.0`
- Tag object: `33317381aeab22b4639aa1733658b1c23e2baa2a`
- Peeled commit: `00d273c3bf3fa0b8009195c67be354df907c4a41`
- Imported source paths: `docs/users-guide.md` and
  `docs/v0-12-0-migration-guide.md`
- Local paths and Secure Hash Algorithm 256-bit (SHA-256) checksums:
  - `docs/ortho-config-users-guide.md`:
    `cf9bfb6f8d1b51a6153cca43d1c3b11d1ce9078a62e1163e7d889772bd5e7eaf`
  - `docs/ortho-config-v0-12-0-migration-guide.md`:
    `1df1d8a62835f0208af65ea88121fb4c6a8a2c174bfe1e8a679077a9d77447e1`
- The unversioned local user's guide tracks the current release, matching the
  upstream file name. The previous v0.10.0 bytes are retained under the
  versioned local path below.

## Historical import: v0.10.0

- Tag: `v0.10.0`
- Tag object: `996e5a1c9f22ace4f55bf5dcc196d2c0524262bf`
- Peeled commit: `38812c563e3953a490e3efc202609f37e21a0517`
- Byte-preserved local paths and SHA-256 checksums:
  - `docs/ortho-config-v0-10-0-users-guide.md`:
    `84d1c97b77024224dc9220a12d4b749205d9bb2db54849185da21c969dda5575`
  - `docs/ortho-config-v0-10-0-migration-guide.md`:
    `b5331aa6cfcc07b3dcd188c620db98d0a1a1f13b0c8ef96d88913d701bca25bf`
- The v0.10.0 user's guide was previously stored at
  `docs/ortho-config-users-guide.md`; that path now holds the v0.12.0 bytes and
  the historical copy preserves the earlier content and checksum.

## Local compatibility wrappers

- `docs/v0-12-0-migration-guide.md` preserves the imported v0.12.0 migration
  sections and headings while pointing every user-guide reference at
  `docs/ortho-config-users-guide.md`; the profile metadata example links to the
  advertised profile-support section it describes. Its SHA-256 checksum is
  `c2799b24fe8d8c0de8198bec327c3076f598f50f35be21804d727438004557dc`. This is
  separate from the byte-preserved source checksum.
- `docs/v0-10-0-migration-guide.md` preserves the imported v0.10.0 migration
  sections and headings while pointing every user-guide reference at the
  historical `docs/ortho-config-v0-10-0-users-guide.md`. Its revised SHA-256
  checksum is
  `85852867a113a44e0989cd2525da89adb6b0043edd0390f0bbabe8b77e7f832e`.
- Relative-link mappings applied to both wrappers: `users-guide.md#<anchor>`
  keeps its anchor and gains the local imported-guide filename; the wrapper
  source link at the foot of each file names the immutable upstream commit.

## Compatibility targets for relative links

The imported guides contain relative links that do not exist in this
repository. The following local pages resolve those links without copying
upstream content; each points at its corresponding file at an immutable
upstream commit.

- `docs/v0-9-0-migration-guide.md` and `docs/v0-10-0-migration-guide.md` point
  at the v0.10.0 commit `38812c563e3953a490e3efc202609f37e21a0517`.
- `docs/v0-11-0-migration-guide.md` points at the v0.11.0 peeled commit
  `239f53cd5754f9e00a2b294ed4f2832147ba418d`.
- `docs/adrs/adr-0004-cargo-external-subcommand-entry-point.md` points at the
  v0.10.0 commit above.
- `docs/adrs/adr-0029-windows-path-shapes-in-injected-working-directories.md`
  points at the v0.12.0 commit `00d273c3bf3fa0b8009195c67be354df907c4a41`.
- `ortho_l10n/README.md`, `examples/hello_world/README.md`,
  `docs/cargo-orthohelp-design.md`, and `docs/cargo-orthohelp-api-guide.md`
  resolve the remaining relative links. The cargo-orthohelp compatibility pages
  route to both the v0.12.0 and historical v0.10.0 immutable sources, and the
  API page exposes the `structured-output-rule` anchor used by the v0.12.0
  guide.

Reader-facing corrections for imported relative links and examples are in
[the v0.12.0 import notes](./ortho-config-v0-12-0-import-notes.md).

## Known relative-link collision

The imported v0.12.0 user's guide links to
`developers-guide.md#development-build-standard` and
`developers-guide.md#the-manual-requirement-schema-contract`. In this
repository that relative path resolves to the ddlint developer's guide, not
OrthoConfig's guide. The imported bytes remain unchanged; this repository
provides local routing sections at both anchors in `docs/developers-guide.md`
that link to the upstream contracts. The collisions are recorded as known
provenance exceptions, and the corresponding OrthoConfig sections are available
at the immutable upstream targets:

- <https://github.com/leynos/ortho-config/blob/00d273c3bf3fa0b8009195c67be354df907c4a41/docs/developers-guide.md#development-build-standard>
- <https://github.com/leynos/ortho-config/blob/00d273c3bf3fa0b8009195c67be354df907c4a41/docs/developers-guide.md#the-manual-requirement-schema-contract>

The guide also links `../CHANGELOG.md` and `../README.md`, which resolve to
this repository's changelog and README. The upstream release notes and project
README are available at the immutable targets:

- <https://github.com/leynos/ortho-config/blob/00d273c3bf3fa0b8009195c67be354df907c4a41/CHANGELOG.md>
- <https://github.com/leynos/ortho-config/blob/00d273c3bf3fa0b8009195c67be354df907c4a41/README.md>

The byte-preserved v0.12.0 migration guide keeps upstream-relative
`users-guide.md` links. Readers who open that file directly should use
`docs/v0-12-0-migration-guide.md`, the compatibility wrapper, for locally
resolved links. The imported file is deliberately not edited to retarget those
links; that is an accepted exception required by the byte-for-byte import rule.
The contents index and
[the import notes](./ortho-config-v0-12-0-import-notes.md) provide the
reader-facing routes.
