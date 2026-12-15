---
paths:
  - "programs/claude-code/default.nix"
  - "programs/claude-code/codegen/settings.nix"
  - "programs/claude-code/codegen/profile.nix"
  - "programs/claude-code/link/**"
  - "programs/claude-code/load/**"
  - "programs/agents/hooks/guards/secret-guard/**"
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

`programs/` takes the map as a plain parameter and stays host-agnostic: it
gates on what it was handed, it never looks a host up. `programs/agents`
(`lib/mcp.nix`) is the worked example - catalog entries name the secrets they
need (`env.FIGMA_API_KEY = "figma-token"`), unavailable entries are dropped
before any flavor sees them, and names are validated against the full catalog
so a typo still aborts while an unavailable server stays silent.
