# lean-files's own rules for agents

- Everything is Lean; no dependencies (Lean core and `git` only).
- `lake test` is the library's gate (`Tests/Main.lean`).
- Modules: `LeanFiles/Rule.lean` (the pure predicate engine),
  `LeanFiles/Index.lean` (the git index checker and the hook's `main`),
  `LeanFiles/Hooks.lean` (the installer and launcher). A consumer pins a
  commit carrying a `pin/<sha12>` tag here.
