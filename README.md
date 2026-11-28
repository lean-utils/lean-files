# lean-files

The owner's shared file-type rule for the Lean repositories: which tracked
paths and git modes a repository may hold. No dependencies.

- Default: only `.lean` and `.md`. `.c`/`.h` only under one named directory
  (`Rule.cDir`). Any other path only as an exact-path `Exception` (with its
  reason, and optionally its fixed text) or an `Asset` (with its provenance).
- Modes: symlinks (120000), submodules (160000), the executable bit (100755,
  except at `Rule.executables`, whose paths must have it) and tracked `.lake/` paths are refused.
- An entry of the rule that matches no tracked file fails the check.
- `LeanFiles.check` validates the whole staged index (rename destinations
  included) and fails closed without git; call it from `lake test` and
  `.rr2/check`, and `LeanFiles.hookMain` from the `pre-commit` executable.
- `lake exe setup-hooks` (`def main := LeanFiles.Hooks.main`) copies the
  executable into the common `.git/hooks/pre-commit` (linked worktrees share
  it); it reports an existing foreign hook or `core.hooksPath` instead of
  replacing it. The hook is fast feedback only; the gate is `lake test`.

Each repository keeps a small `Files.lean` with its `Rule` and a
`DECISIONS.md` entry for each exception.

Known hole: an extension check does not see content (a script inside a `.md`).

## License

Apache License 2.0, see `LICENSE`.
