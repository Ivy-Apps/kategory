# Rust stack

| tool | purpose | standard item | Justfile recipe | CI step | traps |
|---|---|---|---|---|---|
| `rust-toolchain.toml` with an exact `channel = "1.N.0"` and the rustfmt and clippy components | toolchain pin | - | - | rustup reads the file; no install step | Never `channel = "stable"`: a new toolchain brings new lints and new formatting. |
| rustfmt `cargo fmt --all` | format | `formatter` | `fmt`; `check` runs `cargo fmt --all --check` | - | Add `rustfmt.toml` only for non-default options. |
| clippy `cargo clippy --all-targets --all-features -- -D warnings` | lint | `linter` | `lint` | - | Set levels in `Cargo.toml` `[lints]`. No native baseline: `#[expect(lint, reason = "baseline")]` errors once fixed, so it ratchets. |
| `cargo test --all-targets` and `cargo test --doc` | unit tests | `unit-tests` | `test` | - | Keep cargo-nextest only where it is in use. It skips doctests, so `cargo test --doc` still runs. |
| proptest as a dev-dependency | property tests | `property-tests` | runs inside `test` | - | Commit the `proptest-regressions/` files: they hold the failing seeds. |
| workspace crate boundaries | architecture | `architecture-checks` | none: the compiler checks `Cargo.toml` dependencies | - | No mature module-rule tool exists. Split layers into crates. |
| cargo-mutants `--in-diff` | mutation | `mutation-testing` | `mutation-diff` runs `cargo mutants --in-diff <diff file>` | Its own workflow, never in `just check` | A test-only change yields no mutants. |
| Rust CI actions | CI setup | `ci-just-check` | - | `Swatinem/rust-cache`, plus `taiki-e/install-action` for cargo-mutants or nextest | Pin each action by SHA. |

No reference repo proves these rows yet. Confirm each with the owner.
