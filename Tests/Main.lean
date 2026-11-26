import LeanFiles.Index
import LeanFiles.Hooks

/-! The library's own tests: the predicate over a table of paths and modes,
the index checker over temporary repositories (renames, a symlink, an
executable bit, a `.lake/` file, a stale entry, a fixed text), and the hook
installer over a temporary repository. -/

open LeanFiles

def rule : Rule :=
  { cDir := some "native/"
    exceptions := [{ path := "lean-toolchain", reason := "Lake reads it" },
      { path := ".rr2/check", reason := "the gate", text := some "#!/usr/bin/env -S lake test\n" }]
    executables := [".rr2/check"]
    assets := [{ path := "assets/a.png", provenance := "drawn by the owner" }] }

def pathTable : List (String × Bool) :=
  [("A.lean", true), ("docs/x.md", true), ("native/a.c", true), ("native/Sub/a.h", true),
   ("a.c", false), ("Native/a.c", true), ("src/a.c", false), ("a.sh", false), ("a.txt", false),
   ("a.LEAN", false), ("lean-toolchain", true), ("lean-toolchain2", false),
   ("assets/a.png", true), ("assets/b.png", false), (".lake/x.lean", false), ("a/.lake/x.md", false),
   (".Lake/x.lean", false)]

def modeTable : List (String × String × Bool) :=
  [("100644", "A.lean", true), ("100644", ".rr2/check", false), ("100755", "A.lean", false), ("100755", ".rr2/check", true),
   ("120000", "A.lean", false), ("160000", "A.lean", false), ("040000", "A.lean", false)]

def run (cwd : System.FilePath) (args : Array String) (env : Array (String × Option String) := #[]) : IO Unit := do
  let out ← IO.Process.output { cmd := "git", args, cwd, env }
  if out.exitCode != 0 then throw <| IO.userError s!"git {args} failed: {out.stderr}"

def write (dir : System.FilePath) (path text : String) : IO Unit := do
  let p := dir / path
  if let some d := p.parent then IO.FS.createDirAll d
  IO.FS.writeFile p text

/-- A fresh repository holding a committed clean state. -/
def freshRepo : IO System.FilePath := do
  let dir ← IO.FS.createTempDir
  run dir #["init", "-q"]
  run dir #["config", "user.email", "t@example.invalid"]
  run dir #["config", "user.name", "t"]
  write dir "A.lean" "def a := 1\n"
  write dir "README.md" "# r\n"
  write dir "lean-toolchain" "x\n"
  write dir ".rr2/check" "#!/usr/bin/env -S lake test\n"
  write dir "assets/a.png" "png"
  run dir #["add", "."]
  run dir #["update-index", "--chmod=+x", ".rr2/check"]
  run dir #["commit", "-q", "-m", "init"]
  return dir

def checkIn (dir : System.FilePath) (r : Rule) : IO UInt32 := do
  let old ← IO.currentDir
  IO.Process.setCurrentDir dir
  try
    -- The inherited index is the one the tests' own git sets, never.
    LeanFiles.check r "test" none none
  finally IO.Process.setCurrentDir old

def indexCases : IO (List String) := do
  let mut fails := []
  let mut expect := fun (name : String) (dir : System.FilePath) (r : Rule) (want : UInt32) => do
    let got ← checkIn dir r
    pure (if got == want then [] else [s!"index: {name}: exit {got}, wanted {want}"])
  let d ← freshRepo
  fails := fails ++ (← expect "clean" d rule 0)
  -- A rename to an allowed name passes; to a disallowed name its destination fails.
  run d #["mv", "A.lean", "B.lean"]
  fails := fails ++ (← expect "rename to Lean" d rule 0)
  run d #["mv", "B.lean", "B.sh"]
  fails := fails ++ (← expect "rename destination" d rule 1)
  run d #["mv", "B.sh", "A.lean"]
  fails := fails ++ (← expect "renamed back" d rule 0)
  -- A symlink.
  IO.FS.createDirAll (d / "l")
  discard <| IO.Process.output { cmd := "ln", args := #["-s", "A.lean", "link.lean"], cwd := d }
  run d #["add", "link.lean"]
  fails := fails ++ (← expect "symlink" d rule 1)
  run d #["rm", "-q", "--cached", "link.lean"]
  -- The executable bit.
  run d #["update-index", "--chmod=+x", "A.lean"]
  fails := fails ++ (← expect "executable bit" d rule 1)
  fails := fails ++ (← expect "executable bit at a named path" d { rule with executables := "A.lean" :: rule.executables } 0)
  run d #["update-index", "--chmod=-x", "A.lean"]
  -- The named executable losing its bit is no fault of the mode rule; its text is checked.
  write d ".rr2/check" "#!/bin/sh\n"
  run d #["add", ".rr2/check"]
  fails := fails ++ (← expect "fixed text changed" d rule 1)
  write d ".rr2/check" "#!/usr/bin/env -S lake test\n"
  run d #["add", ".rr2/check"]
  -- `add` stages the work tree's mode, 100644; the rule wants 100755.
  fails := fails ++ (← expect "named executable at 100644" d rule 1)
  run d #["update-index", "--chmod=+x", ".rr2/check"]
  fails := fails ++ (← expect "fixed text restored" d rule 0)
  -- A `.lake/` file, added by force.
  write d ".lake/x.lean" "x"
  run d #["add", "-f", ".lake/x.lean"]
  fails := fails ++ (← expect ".lake file" d rule 1)
  run d #["rm", "-q", "--cached", ".lake/x.lean"]
  -- A stale entry.
  fails := fails ++ (← expect "stale exception" d { rule with exceptions := { path := "gone.txt", reason := "r" } :: rule.exceptions } 1)
  fails := fails ++ (← expect "stale asset" d { rule with assets := { path := "gone.png", provenance := "p" } :: rule.assets } 1)
  -- C under the binding directory.
  write d "native/a.c" "int a;"
  run d #["add", "native/a.c"]
  fails := fails ++ (← expect "C under the binding directory" d rule 0)
  fails := fails ++ (← expect "C without a binding directory" d { rule with cDir := none } 1)
  -- A named index that does not exist.
  let old ← IO.currentDir
  IO.Process.setCurrentDir d
  let missing ← LeanFiles.check rule "test" (some (d / "no-such-index").toString) none
  IO.Process.setCurrentDir old
  if missing != 1 then fails := fails ++ ["index: a missing index file passed"]
  IO.FS.removeDirAll d
  return fails

def hookCases : IO (List String) := do
  let mut fails := []
  let d ← IO.FS.createTempDir
  run d #["init", "-q"]
  let old ← IO.currentDir
  IO.Process.setCurrentDir d
  let hook := d / ".git" / "hooks" / "pre-commit"
  let a ← Hooks.setup
  let installed ← hook.pathExists
  let b ← Hooks.setup
  if a != 0 || !installed || b != 0 then fails := fails ++ ["hooks: install, then again"]
  -- Another hook is reported, never replaced.
  IO.FS.removeFile hook
  IO.FS.writeFile hook "#!/bin/sh\nexit 0\n"
  let c ← Hooks.setup
  if c != 1 || (← IO.FS.readFile hook) != "#!/bin/sh\nexit 0\n" then fails := fails ++ ["hooks: a foreign hook was replaced"]
  -- core.hooksPath is reported.
  IO.FS.removeFile hook
  run d #["config", "core.hooksPath", "elsewhere"]
  let e ← Hooks.setup
  if e != 1 || (← hook.pathExists) then fails := fails ++ ["hooks: core.hooksPath ignored"]
  IO.Process.setCurrentDir old
  IO.FS.removeDirAll d
  return fails

def main : IO UInt32 := do
  let mut fails := []
  for (p, want) in pathTable do
    if (rule.pathFault p).isNone != want then fails := fails ++ [s!"path {p}: wanted {want}"]
  for (m, p, want) in modeTable do
    if (rule.modeFault m p).isNone != want then fails := fails ++ [s!"mode {m} {p}: wanted {want}"]
  if (rule.stale ["lean-toolchain"]).length != 2 then fails := fails ++ ["stale: wanted 2"]
  fails := fails ++ (← indexCases) ++ (← hookCases)
  for f in fails do IO.eprintln s!"FAIL {f}"
  IO.println s!"lean-files tests: {fails.length} failures"
  return if fails.isEmpty then 0 else 1
