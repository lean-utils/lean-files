/-! The hook installer. `lake exe setup-hooks` (a repository's one-line
`main := LeanFiles.Hooks.main`) copies its own native executable into the
common `.git/hooks/pre-commit`, which linked worktrees inherit: no
`core.hooksPath`, no tracked shell shim. When that copy runs under the name
`pre-commit` it is the launcher: it runs `lake exe pre-commit --index FILE` at
the work tree's root with git's repository variables cleared (githooks(5):
a hook that runs git in another repository must clear them; Lake does).
An existing hook that is not this launcher is reported, never replaced.
Git cannot install a hook on clone, so the hook is fast feedback only; the
gate is `lake test` and `.rr2/check`. -/

namespace LeanFiles.Hooks

/-- Embedded in the executable; its presence in a hook file says it is ours. -/
def marker : String := "lean-files-launcher-v1"

/-- Whether `needle` occurs in `hay`. -/
def contains (hay needle : ByteArray) : Bool := Id.run do
  if needle.size == 0 then return true
  if hay.size < needle.size then return false
  for i in [0:hay.size - needle.size + 1] do
    if hay[i]! == needle[0]! && hay.extract i (i + needle.size) == needle then return true
  return false

def isLauncher (bytes : ByteArray) : Bool := contains bytes marker.toUTF8

def git (args : Array String) : IO IO.Process.Output :=
  IO.Process.output { cmd := "git", args }

def gitOk (args : Array String) : IO String := do
  let out ← git args
  if out.exitCode != 0 then
    throw <| IO.userError s!"git {" ".intercalate args.toList} failed: {out.stderr.trimAscii}"
  return out.stdout.trimAscii.toString

def hookPath : IO System.FilePath := do
  let common ← gitOk #["rev-parse", "--path-format=absolute", "--git-common-dir"]
  return System.FilePath.mk common / "hooks" / "pre-commit"

/-- Installs the running executable as the pre-commit hook; 0 when installed
or already ours, 1 on a conflict or failure. -/
def setup : IO UInt32 := do
  let hooksPath ← git #["config", "--get", "core.hooksPath"]
  if hooksPath.exitCode == 0 && !hooksPath.stdout.trimAscii.isEmpty then
    IO.eprintln s!"setup-hooks: core.hooksPath is set to {hooksPath.stdout.trimAscii}, so .git/hooks is not used; unset it and run again"
    return 1
  let target ← hookPath
  let me ← IO.appPath
  let mine ← IO.FS.readBinFile me
  if !isLauncher mine then
    IO.eprintln "setup-hooks: this executable does not carry the launcher marker"
    return 1
  if ← target.pathExists then
    if (← target.isDir) || (← target.symlinkMetadata).type == .symlink then
      IO.eprintln s!"setup-hooks: {target} exists and is not a regular file; not replacing it"
      return 1
    let old ← IO.FS.readBinFile target
    if !isLauncher old then
      IO.eprintln s!"setup-hooks: {target} is another hook; not replacing it (merge by hand: call `lake exe pre-commit --index FILE` from it)"
      return 1
    if old == mine then
      IO.println s!"setup-hooks: {target} is up to date"
      return 0
  if let some dir := target.parent then IO.FS.createDirAll dir
  let tmp := target.withExtension "tmp"
  IO.FS.writeBinFile tmp mine
  let rwx : IO.AccessRight := { read := true, write := true, execution := true }
  let rx : IO.AccessRight := { read := true, execution := true }
  IO.setAccessRights tmp { user := rwx, group := rx, other := rx }
  IO.FS.rename tmp target
  IO.println s!"setup-hooks: installed {target}"
  return 0

/-- The launcher: `lake exe pre-commit --index FILE` in the work tree, with
every variable `git rev-parse --local-env-vars` names cleared. -/
def launch : IO UInt32 := do
  let index ← gitOk #["rev-parse", "--path-format=absolute", "--git-path", "index"]
  let vars := (← gitOk #["rev-parse", "--local-env-vars"]).splitOn "\n" |>.filter (!·.isEmpty)
  let child ← IO.Process.spawn
    { cmd := "lake", args := #["exe", "pre-commit", "--index", index],
      env := vars.toArray.map fun v => (v, none) }
  child.wait

/-- A repository's `setup-hooks` `main`. -/
def main : IO UInt32 := do
  try
    let me ← IO.appPath
    if me.fileName == some "pre-commit" then launch else setup
  catch e =>
    IO.eprintln s!"setup-hooks: {e}"
    return 1

end LeanFiles.Hooks
