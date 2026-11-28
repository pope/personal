# Nix & NixOS Commit Checks

Verify Nix files and flake health before committing:

1. **Format**:
   - Prefer the repository's flake formatter when available: `nix fmt`
   - Otherwise format Nix files directly with `nixfmt` (for example, `nixfmt <files>`).
1. **Lint**:
   - Run `statix check` to catch Nix anti-patterns.
   - Run `deadnix` to catch unused bindings and arguments.
1. **Evaluate / Check** (when `nix-daemon` is reachable):
   - Run `nix flake check` or evaluate the affected NixOS / Home Manager / package derivations (for example, `nix eval .#...`) to verify there are no evaluation errors.
   - If running inside a sandbox without Nix daemon access, run the local formatters and linters (`nixfmt`, `statix`, `deadnix`) and note that full `nix flake check` should be run outside the sandbox.
