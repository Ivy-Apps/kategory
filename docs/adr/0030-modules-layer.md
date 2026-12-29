# Host modules get their own layer

## Context

Some config must take part in a host's activation: a systemd user unit, for
example, such as the one that runs `state listener` always. A Home Manager
module does that. But the parts it runs, such as `kernel/`, must stay
host-agnostic: they know nothing of hosts, users or activation, so any flake
can reuse them. A module inside a part would break that rule.

## Decision

- **`modules/<name>/default.nix` holds a Home Manager (or NixOS) module.**
  It is a closure: it takes the packages it needs and returns the module.
- **It is reached only through a thin adapter.** `flake.nix` imports
  `adapters/<name>.nix`, which calls the module's `default.nix`. The module
  never sees `inputs`.
- **A module imports only its own folder and the `default.nix` of a tool or an
  app.** Its adapter passes in anything else. Deslop's
  `a-module-uses-only-entry-points` rule enforces it (ADR 0008).
- **The flake output is `homeModules.<name>`**, Home Manager's own name for
  module outputs. The first is `homeModules.state-listener`.
- Imports flow:

  ```
  flake.nix -> adapters/ -> modules/ -> tools/, apps/
  ```

## Consequences

- Any kategory user gets a host service by importing one output and
  enabling it. The module owns the unit; the host only orders its own units
  after it.
- Every other part stays host-agnostic: the host-facing part lives in one place.
- One more layer and one more flake input (`home-manager`).
- A module's check proves the generated config, not a running service.

## Considered options

- **A module inside the part it runs.** Rejected: the part then knows of
  activation, and the host-agnostic rule loses its meaning.
- **Leave the unit to each host.** Rejected: every user writes the same unit
  by hand, and its `state` can drift from the sessions' one.
