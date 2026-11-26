/-! The file-type rule, pure: which tracked paths and modes a repository of
the owner's may hold. Only Lean and Markdown by default; C (`.c`, `.h`) only
under one named binding directory; every other path only as an exact-path
exception with its reason, or as an asset with its provenance. A repository
keeps its own `Rule` value (its `Files.lean`) and records each exception's
reason in its `DECISIONS.md`.

Known hole: an extension check does not see content (a script inside a
`.md`, text that a tool executes). -/

namespace LeanFiles

/-- An exact path admitted whatever its extension. `text`, when given, is the
file's whole text, which the index checker compares with the committed blob. -/
structure Exception where
  path : String
  reason : String
  text : Option String := none

/-- An asset file admitted by its exact path, with where it came from. -/
structure Asset where
  path : String
  provenance : String

structure Rule where
  /-- The one directory (prefix, ending in `/`) under which `.c` and `.h` are admitted. -/
  cDir : Option String := none
  exceptions : List Exception := []
  /-- The exact paths that carry the executable bit: each must be mode 100755, and no other path may. -/
  executables : List String := []
  assets : List Asset := []

namespace Rule

/-- Whether a path has a `.lake` component (a tracked build directory); case
is ignored because macOS's file system ignores it. -/
def inLake (path : String) : Bool :=
  (path.toLower.splitOn "/").any (· == ".lake")

def isC (path : String) : Bool := path.endsWith ".c" || path.endsWith ".h"

def underC (r : Rule) (path : String) : Bool :=
  match r.cDir with
  | some d => path.toLower.startsWith d.toLower
  | none => false

def named (r : Rule) (path : String) : Bool :=
  r.exceptions.any (·.path == path) || r.assets.any (·.path == path)

/-- The fault of a path's name, if any. -/
def pathFault (r : Rule) (path : String) : Option String :=
  if inLake path then some s!"{path}: a tracked `.lake/` path"
  else if r.named path then none
  else if path.endsWith ".lean" || path.endsWith ".md" then none
  else if isC path then
    if r.underC path then none else some s!"{path}: C outside the binding directory"
  else some s!"{path}: neither Lean, Markdown nor a named exception"

/-- The fault of an index entry's git mode, if any. -/
def modeFault (r : Rule) (mode path : String) : Option String :=
  match mode with
  | "100644" =>
    if r.executables.contains path then some s!"{path}: named as executable but its mode is 100644" else none
  | "100755" => if r.executables.contains path then none else some s!"{path}: the executable bit (mode 100755)"
  | "120000" => some s!"{path}: a symlink (mode 120000)"
  | "160000" => some s!"{path}: a submodule (mode 160000)"
  | m => some s!"{path}: unexpected mode {m}"

/-- The rule's entries (exceptions, assets, executables) that match none of
`tracked`, one fault each: an entry that outlives its file fails the check. -/
def stale (r : Rule) (tracked : List String) : List String :=
  let names := r.exceptions.map (·.path) ++ r.assets.map (·.path) ++ r.executables
  (names.eraseDups.filter (!tracked.contains ·)).map fun p => s!"{p}: the rule names it but no tracked file has this path"

end Rule
end LeanFiles
