# Differential datalog linter (ddlint)

[![Ask DeepWiki](https://deepwiki.com/badge.svg)](
https://deepwiki.com/leynos/ddlint)

This is a generated project using [Copier](https://copier.readthedocs.io/).

## Logging

`ddlint` uses the [`log`](https://docs.rs/log/) crate to emit parser warnings.
Initialize a logger in your `main` function to display these messages. The
[`env_logger`](https://docs.rs/env_logger/) crate is a simple option:

```rust,no_run
fn main() {
    // Cargo.toml: env_logger = "0.11"
    env_logger::init();
    // run ddlint or your integration here
}
```

Control the verbosity with the `RUST_LOG` environment variable. For example,
you can set `RUST_LOG=warn` to display warnings.

## Install the documentation generator

This section resolves a relative link in the imported OrthoConfig guides.
ddlint does not use `cargo-orthohelp`; OrthoConfig's installation instructions
are in [the immutable upstream README][ortho-config-readme-install].

[ortho-config-readme-install]:
  https://github.com/leynos/ortho-config/blob/00d273c3bf3fa0b8009195c67be354df907c4a41/README.md#install-the-documentation-generator
