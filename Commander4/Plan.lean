import Commander4.Presentation

namespace Commander4
open Lean

/-
<?why>coordinate local files and multi turn requests
<?what>prepared command parts and execution plans
<?how>snapshot file inputs and retain model turns through retries
-/

/- Pure code -/

inductive FileOperation where
  | read (path : Path)
  | save (path : Path) (target : Format)
  | edit (path : Path) (adding : Bool)

structure Part where
  name : String
  spec : Checked (Option Json) := .ok none
  limit : Option WordLimit := none
  file : Option FileOperation := none
  context : Origins := []
  parameters : Bindings := {}

/-<proposition>choose the direct or combined prompt for one command-/
private def partPrompt (cfg : Config) (part : Part) (input : String) (combined : Bool) : Checked String := do
  match part.name with
  | "call" => return input
  | "resume" => return "Continue this conversation: " ++ input
  | "instruction" => return part.parameters["extra"]?.getD ""
  | "load" | "export" => throw "Local file commands must run separately"
  | name =>
    let hasCombined := (cfg.get name).templates.contains "combine_prompt"
    let key := if combined && hasCombined then "combine_prompt" else "prompt"
    let fields := Std.HashMap.ofList [("input",input),("content",input),("filter",input),("instruction",input)]
    cfg.render name key (fields.union part.parameters)

/-<proposition>share the input across all instructions-/
def renderParts (cfg : Config) (parts : List Part) (input : String) : Checked String := do
  if let [part] := parts then return ← partPrompt cfg part input false
  let instructions ← parts.mapM fun part => do
    let rule ← partPrompt cfg part "(the SHARED INPUT below)" true
    return "[" ++ part.name ++ "]\n" ++ rule
  cfg.render "combine" "prompt" (Std.HashMap.ofList [("instructions",String.intercalate "\n\n" instructions),("input",input)])

structure Edit where
  path : Path
  adding : Bool
  original : Option String

/-<proposition>insert one separating newline when needed-/
def Edit.contents (edit : Edit) (generated : String) :=
  let old := edit.original.getD ""
  let separator := if old.isEmpty || old.endsWith "\n" || generated.isEmpty then "" else "\n"
  if edit.adding then old ++ separator ++ generated else generated

/- IO -/

/-<proposition>distinguish a missing file from an empty file-/
private def readOptional (path : Path) : IO (Option String) := do
  if ← (System.FilePath.mk path).pathExists then return some (← IO.FS.readFile path)
  return none

/-<proposition>capture existing contents before invoking the model-/
def prepare (parts : List Part) : RunM (List Part × List Edit) := do
  let mut prepared := []
  let mut edits := []
  for part in parts do
    match part.file with
    | none => prepared := part :: prepared
    | some (.edit path adding) =>
      let full ← absolute path
      let original ← readOptional full
      unless adding || original.isSome do throw (.configurationError s!"Missing file {full}")
      let existing := original.getD ""
      let previous ← record (if original.isSome then "load" else "load-missing") full existing []
      let fields := Std.HashMap.ofList [("path",full),("existing",existing)]
      prepared := {part with parameters := fields, context := previous.origin} :: prepared
      edits := Edit.mk full adding original :: edits
    | _ => throw (.configurationError "Local file commands must run separately")
  return (prepared.reverse, edits.reverse)

/-<proposition>check the original contents again before replacement-/
def commitEdits (edits : List Edit) (generated : Result) : RunM Result := do
  let mut result := generated
  for edit in edits do
    if (← readOptional edit.path) != edit.original then throw (.fileChanged edit.path)
    let contents := edit.contents result.text
    atomicWrite edit.path contents
    let op := if edit.adding then "append-file" else "update-file"
    result ← record op edit.path contents result.origin
  return result

/-<proposition>execute local commands without a model-/
def localFile (op : FileOperation) (input : Result) : RunM Result := do
  match op with
  | .read path =>
    let full ← absolute path
    record "load" full (← IO.FS.readFile full) []
  | .save path target =>
    let full ← absolute path
    let title := (System.FilePath.mk full).fileName.getD path
    let contents := if target == .html then htmlDocument title input.text else input.text
    atomicWrite full contents
    let saved ← record "export" full contents input.origin
    return {saved with text := input.text}
  | .edit .. => throw (.configurationError "File edits require a model response")

/-<proposition>retain the latest turn even if validation later fails-/
private def observe (chat : Option Session) (turn : Turn) : RunM Unit := do
  if let some handle := chat then
    if turn.sessionId.isNone then throw (.invalidResult "No session ID")
    handle.state.set (some turn)

/-<proposition>retry complete responses in the original session-/
private def modelTurns (cfg : Config) (opts : Options) (chat : Option Session) (bypass : Bool)
    (name message : String) (parents : Origins) (bound : Option WordLimit) : RunM Result := do
  let saved ← match chat with
    | some handle => handle.state.get
    | none => pure none
  let sid := saved.bind Turn.sessionId
  let initial ← fromCheck (flagsFor opts bypass sid.isSome)
  let ephemeral := initial.any fun flag => flag.key == "--ephemeral" && flag.value != some "false"
  if chat.isSome && ephemeral then throw (.configurationError "Reusable sessions cannot be ephemeral")
  let requestedDir := (initial.find? fun flag => flag.key == "--cd").bind Flag.value
  let cwd ← match saved with
    | some previous => pure previous.workingDirectory
    | none => absolute (requestedDir.getD ".")
  let selected := if saved.isSome then initial.filter (fun flag => flag.key != "--cd") else initial
  let previous := (saved.map fun turn => turn.result.origin).getD []
  let mut turn ← execute opts selected sid cwd name message (previous ++ parents)
  observe chat turn
  let some limit := bound | return turn.result
  for attempt in [:limits.trimRetries.val] do
    let actual := (words turn.result.text).length
    if actual ≤ limit.val then return turn.result
    if ephemeral || turn.sessionId.isNone then throw (.trimRetryUnavailable turn.result)
    let fields := Std.HashMap.ofList [("words",toString limit.val),("actual_words",toString actual),
      ("attempt",toString (attempt+1)),("input",turn.result.text)]
    let retry ← fromCheck (cfg.render "trim" "retry_prompt" fields)
    let flags ← fromCheck (flagsFor opts bypass true)
    let resumed := flags.filter fun flag => flag.key != "--cd"
    turn ← execute opts resumed turn.sessionId cwd "trim-retry" retry turn.result.origin
    observe chat turn
  if (words turn.result.text).length > limit.val then
    throw (.trimLimitExceeded limit (limits.trimRetries.val + 1) turn.result)
  return turn.result

/-<proposition>scope the output schema to one request and its retries-/
def request (cfg : Config) (opts : Options) (chat : Option Session) (bypass : Bool)
    (name : String) (parts : List Part) (input : Result) (spec : Option Json) : RunM Result := do
  let message ← fromCheck (renderParts cfg parts input.text)
  let parents := input.origin ++ parts.flatMap Part.context
  let bound := (parts.filterMap Part.limit).min?
  let perform := fun options => modelTurns cfg options chat bypass name message parents bound
  let mut selected := spec
  for part in parts do
    if (← fromCheck part.spec).isSome then continue
    let flags ← fromCheck (flagsFor (cfg.resolve [part.name]) bypass false)
    if let some path := (flags.find? fun flag => flag.key == "--output-schema").bind Flag.value then
      let external ← fromCheck (parseJSON (← IO.FS.readFile path))
      if let some other := selected then
        if external != other then throw (.configurationError "Conflicting output schemas")
      selected := some external
  let some chosen := selected | return ← perform opts
  IO.FS.withTempDir fun dir => do
    let path := dir / "schema.json"
    IO.FS.writeFile path chosen.compress
    perform {opts with outputSchema := some path.toString}

end Commander4
