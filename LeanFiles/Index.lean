import LeanFiles.Rule

/-! The git index checker: validates the whole staged index (so a rename's
destination as well as any other entry) against a `Rule`, reading modes and
blobs from the index and the object store, never the work tree. It fails
closed: no git, an unreadable record, a non-UTF-8 path or an unmerged entry
is a failure. The hook (`hookMain`), `lake test` and `.rr2/check` all call
`check`. -/

namespace LeanFiles

/-- An index entry as `git ls-files --stage -z` prints it. -/
structure Entry where
  mode : String
  blob : String
  stage : String
  path : String

def records (out : ByteArray) : List ByteArray := Id.run do
  let mut recs := #[]
  let mut start := 0
  for h : i in [0:out.size] do
    if out[i] == 0 then
      recs := recs.push (out.extract start i)
      start := i + 1
  if start < out.size then recs := recs.push (out.extract start out.size)
  return recs.toList

/-- The entries of `git ls-files --stage -z` output, or the fault of a record
that is not one. -/
def entries (out : ByteArray) : List (Except String Entry) :=
  (records out).map fun r =>
    match String.fromUTF8? r with
    | none => .error s!"an index path that is not UTF-8: {(String.fromUTF8Lossy r).quote}"
    | some line =>
      match line.splitOn "\t" with
      | info :: rest@(_ :: _) =>
        match info.splitOn " " with
        | [mode, blob, stage] => .ok { mode, blob, stage, path := "\t".intercalate rest }
        | _ => .error s!"an index entry git ls-files printed as {line.quote}"
      | _ => .error s!"an index entry git ls-files printed as {line.quote}"

/-- Runs git with `GIT_INDEX_FILE` set to `index`, replacement refs off and
the caller's pathspec settings unset; its stdout, or an error naming its
stderr (or the missing git). -/
def gitBytes (index : Option String) (args : Array String) (cwd : Option System.FilePath := none) :
    IO ByteArray := do
  let child ← IO.Process.spawn
    { cmd := "git", args, cwd, stdout := .piped, stderr := .piped, stdin := .null,
      env := #[("GIT_INDEX_FILE", index), ("GIT_NO_REPLACE_OBJECTS", some "1"),
        ("GIT_LITERAL_PATHSPECS", none), ("GIT_GLOB_PATHSPECS", none), ("GIT_NOGLOB_PATHSPECS", none),
        ("GIT_ICASE_PATHSPECS", none)] }
  -- A thread of its own: the read blocks until git exits.
  let stderr ← IO.asTask child.stderr.readToEnd .dedicated
  let out ← child.stdout.readBinToEnd
  let code ← child.wait
  let err ← IO.ofExcept stderr.get
  if code != 0 then throw <| IO.userError s!"git {" ".intercalate args.toList} failed: {err}"
  return out

def gitLine (index : Option String) (args : Array String) : IO String := do
  let out ← gitBytes index args
  let some text := String.fromUTF8? out
    | throw <| IO.userError s!"git {" ".intercalate args.toList} printed bytes that are not UTF-8"
  return text.trimAscii.toString

/-- The faults of the entries at exceptions that fix a text: the object must
be a blob whose bytes are exactly the text. -/
def textFaults (r : Rule) (index : Option String) (es : List Entry) : IO (List String) := do
  let mut out := []
  for ex in r.exceptions do
    let some text := ex.text | continue
    for e in es.filter (·.path == ex.path) do
      let kind ← gitLine index #["cat-file", "-t", e.blob]
      if kind != "blob" then
        out := out ++ [s!"{ex.path}: the index names a {kind}, not a blob"]
      else
        let size ← gitLine index #["cat-file", "-s", e.blob]
        let bytes ← if size == toString text.utf8ByteSize then
            some <$> gitBytes index #["cat-file", "blob", e.blob]
          else pure none
        if bytes != some text.toUTF8 then
          out := out ++ [s!"{ex.path}: its text is not exactly {text.quote}"]
  return out

/-- Checks an index of the repository in the current directory against `r`,
naming each fault on stderr; returns the exit code. The index is `index` when
given (the hook's `--index FILE`), else `inherited` (the caller's
`GIT_INDEX_FILE`), else the repository's own; a named index that does not
exist is rejected, because `git ls-files` reads it as empty. The whole index
is listed from the top of the work tree. -/
def check (r : Rule) (tag : String) (index inherited : Option String := none) : IO UInt32 := do
  let chosen := index <|> inherited
  if let some i := chosen then
    unless ← System.FilePath.pathExists i do
      IO.eprintln s!"{tag}: no index file {i.quote}"
      return 1
  try
    let listed ← gitBytes chosen #["ls-files", "--cached", "--stage", "--full-name", "-z", "--", ":/"]
    let mut faults : List String := []
    let mut es : List Entry := []
    for res in entries listed do
      match res with
      | .error e => faults := faults ++ [e]
      | .ok e =>
        if e.stage != "0" then
          faults := faults ++ [s!"an unmerged entry (stage {e.stage}): {e.path}"]
        else
          faults := faults ++ (r.pathFault e.path).toList ++ (r.modeFault e.mode e.path).toList
          es := es ++ [e]
    faults := faults ++ r.stale (es.map (·.path)) ++ (← textFaults r chosen es)
    for f in faults do
      IO.eprintln s!"{tag}: {f}"
    return if faults.isEmpty then 0 else 1
  catch e =>
    IO.eprintln s!"{tag}: {e}"
    return 1

/-- The `main` of a repository's `pre-commit` executable. -/
def hookMain (r : Rule) (args : List String) : IO UInt32 := do
  let inherited ← IO.getEnv "GIT_INDEX_FILE"
  match args with
  | [] => check r "pre-commit" none inherited
  | ["--index", index] => check r "pre-commit" (some index) inherited
  | _ =>
    IO.eprintln "usage: pre-commit [--index FILE]"
    return 2

end LeanFiles
