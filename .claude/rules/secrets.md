---
paths:
  - "backends/claude-code/default.nix"
  - "backends/claude-code/codegen/settings.nix"
  - "backends/claude-code/codegen/profile.nix"
  - "backends/claude-code/link/**"
  - "backends/claude-code/load/**"
  - "backends/antigravity/secret-paths.nix"
  - "backends/antigravity/secret-guard-paths.nix"
  - "backends/antigravity/settings.nix"
  - "backends/antigravity/launch/**"
  - "backends/antigravity/hooks/env.sh"
  - "backends/antigravity/relay/**"
  - "frontend/hooks/guards/secret-guard/**"
---

## Secrets

**Paths only, never values.** A program receives secrets as `name -> path`
of the decrypted file, for the secrets one host provides. The path is a
build-time string and producing it decrypts nothing. `builtins.readFile` on
a decrypted path would bake plaintext into a world-readable store path: do
not do it. Secrets are read at runtime by the process that needs them.

**Absence is a feature.** A host that lacks a secret simply does not pass it.
Anything depending on a secret keys off its availability and disables itself
where it is absent - never assume every host has every secret, and never add
a placeholder value to make a build pass.

`frontend/` and `backends/` take the map as a plain parameter and stay
host-agnostic: they gate on what they were handed, they never look a host up. `frontend`
(`lib/mcp.nix`) is the worked example - catalog entries name the secrets they
need (`env.FIGMA_API_KEY = "figma-token"`), unavailable entries are dropped
before any flavor sees them, and names are validated against the full catalog
so a typo still aborts while an unavailable server stays silent.
