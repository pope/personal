# Zig (0.17) Commit Checks

Verify Zig code formatting, build graph, and tests before committing:

1. **Format**:
   - Check formatting with `zig fmt --check .` (or format in place with `zig fmt .`).
1. **Build & Test**:
   - Run `zig build test` to execute unit and integration tests.
   - Run `zig build` (or the repository's default build step) to verify all targets compile cleanly.
1. **Dependencies & Build Graph**:
   - If `build.zig` or `build.zig.zon` changed, confirm any updated dependency hashes and `std.Io` / `std.process.Init` entry points build cleanly in the project's Nix devShell or local Zig 0.17 toolchain.
