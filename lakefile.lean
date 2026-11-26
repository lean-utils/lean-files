import Lake
open Lake DSL

-- A warning fails the build: fix the code it names, never turn a linter off.
package «lean-files» where
  testDriver := "tests"
  leanOptions := #[⟨`warningAsError, true⟩]

-- No dependencies: the library uses Lean's core and `git` only.
@[default_target] lean_lib LeanFiles where
  globs := #[.submodules `LeanFiles]

lean_exe tests where
  root := `Tests.Main
