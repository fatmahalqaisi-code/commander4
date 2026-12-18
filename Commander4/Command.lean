import Commander4.Plan

open Lean
namespace Commander4

/-
<?why>keep one result type through composition
<?what>typed commands and validated outputs
<?how>combine response decoders and delay effects until execution
-/

/- Pure code -/

structure Reply where
  replyText : String
  deriving Repr

structure Shortened where private mk ::
  shortenedText : String
  wordLimit : WordLimit
  deriving Repr

structure Formatted where private mk ::
  formattedText : String
  formatName : String
  deriving Repr

structure LoadedFile where private mk ::
  loadedPath : Path
  loadedContent : String
  deriving Repr

structure FileWrite where private mk ::
  writtenPath : Path
  writeMode : WriteMode
  writtenBytes : Length
  deriving Repr

structure Output (α : Type) where private mk ::
  value : α
  result : Result
  deriving Repr

instance : Prompt (Output α) := ⟨Output.result⟩

/-<proposition>read the typed payload-/
def value (output : Output α) := output.value

/-<proposition>count complete words in the final response-/
def wordCount (shortened : Shortened) := (words shortened.shortenedText).length

/-<proposition>keep provenance when decoding domain data-/
def decodeOutput [Prompt β] (decoder : Json → Checked α) (raw : β) : Checked (Output α) := do
  return ⟨← parseJSON (text raw) >>= decoder, toResult raw⟩

/-<proposition>recompute scores locally from saved criteria-/
def rescore [Prompt α] (raw : α) : Checked (Output Assessment) := do
  let assessment ← parseJSON (text raw) >>= readAssessment none
  return ⟨assessment, annotate "judge-data" (text raw) (assessmentJson assessment).compress (origin raw)⟩

/-<proposition>reject zero and negative word limits-/
def mkWordLimit (k : Int) : Checked WordLimit :=
  if h : 0 < k.toNat then .ok ⟨k.toNat,h⟩ else .error "Expected a positive word limit"

/-<proposition>reject zero and negative row counts-/
def mkCount (n : Int) : Checked Count :=
  if h : 0 < n.toNat then .ok ⟨n.toNat,h⟩ else .error "Expected a positive row count"

structure Command (α : Type) where private mk ::
  parts : List Part
  typeName : String
  private decode : Result → Checked (Result → α)
  canonical : α → Result → Result
  chats : List Session
  bypass : Bool

/-<proposition>build a pure decoder independent of file commits-/
private def simple (part : Part) (typeName : String) (decode : Result → Checked α)
    (canonical : α → Result → Result := fun _ raw => raw) : Command α :=
  ⟨[part],typeName,fun raw => (decode raw).map (fun payload _ => payload),canonical,[],false⟩

/-<proposition>check the response schema before decoding the payload-/
private def structured (part : Part) (typeName : String) (decode : Json → Checked α)
    (encode : Option (α → Json) := none) : Command α :=
  simple part typeName (fun raw => do
    let j ← parseJSON raw.text
    if let some spec ← part.spec then Schema.validate spec j
    decode j) (fun payload raw =>
      let content := (encode.map fun f => (f payload).compress).getD raw.text
      annotate (part.name ++ "-data") raw.text content raw.origin)

/-<proposition>return a direct reply-/
def call : Command Reply := simple {name := "call"} "Reply" fun raw => pure ⟨raw.text⟩

/-<proposition>distinguish yes no and unknown-/
def answer : Command (Option Bool) :=
  let spec := objectSchema [("answer",answerSchema)]
  structured {name := "answer", spec := .ok (some spec)} "(Option Bool)"
    fun j => j.getObjValAs? (Option Bool) "answer"

/-<proposition>require a complete response within the requested bound-/
def trim (k : Int) : Command Shortened :=
  let bound := mkWordLimit k
  let part : Part := {
    name := "trim"
    spec := bound.map (fun _ => none)
    limit := bound.toOption
    parameters := Std.HashMap.ofList [("words",toString k)]
  }
  simple part "Shortened" fun raw => do
    let limit ← bound
    ensure ((words raw.text).length ≤ limit.val) "Word limit exceeded"
    return ⟨raw.text,limit⟩

/-<proposition>require the requested number of distinct criteria-/
def rubric (n : Int) : Command Rubric :=
  let spec := (mkCount n).map fun count => some (criteriaSchema count.val false)
  structured {name := "rubric", spec, parameters := Std.HashMap.ofList [("count",toString n)]} "Rubric" (readRubric n.toNat)

/-<proposition>preserve the supplied rubric when scoring-/
def judge (rub : Output Rubric) : Command Assessment :=
  let rows := rub.value.criteria
  let part : Part := {
    name := "judge"
    spec := .ok (some (criteriaSchema rows.length true))
    context := origin rub
    parameters := Std.HashMap.ofList [("rubric",text rub)]
  }
  structured part "Assessment" (readAssessment (some rows)) (some assessmentJson)

/-<proposition>select only exact excerpts from supplied context-/
def cherrypicker [Prompt α] (context : α) : Command Selection :=
  let part : Part := {
    name := "cherrypicker"
    spec := .ok (some selectionSchema)
    context := origin context
    parameters := Std.HashMap.ofList [("context",text context),("indexed_context",indexed (text context))]
  }
  structured part "Selection" (readSelection (text context))

/-<proposition>require a named presentation format-/
def format (target : String) : Command Formatted :=
  let valid := ensure (!(words target).isEmpty) "Expected a format"
  simple {name := "format", spec := valid.map fun _ => none, parameters := Std.HashMap.ofList [("format",target)]}
    "Formatted" fun raw => do valid; return ⟨raw.text,target⟩

/-<proposition>validate a manually supplied schema before use-/
def jeff [Prompt α] (source : α) : Command Json :=
  let spec := do
    let j ← parseJSON (text source)
    Schema.check j
    pure (some j)
  structured {name := "jeff", spec, context := origin source, parameters := Std.HashMap.ofList [("schema",text source)]} "Json" pure

/-<proposition>derive the schema and decode the requested record-/
def jeffAs (α : Type) [s : ToJSONSchema α] [FromJson α] : Command α :=
  let spec := schemaFor α
  let encoded := (spec.toOption.map Json.compress).getD ""
  structured {name := "jeff", spec := spec.map some, parameters := Std.HashMap.ofList [("schema",encoded)]}
    s.typeName fromJson?

/-<proposition>parse the response as a single json value-/
def jsonify : Command Json := structured {name := "jsonify"} "Json" pure

/-<proposition>request a typed account of actions and checks-/
def act : Command ActionReport :=
  structured {name := "act", spec := .ok (some (reportSchema false))} "ActionReport" readAction

/-<proposition>request program artifacts and verification evidence-/
def make : Command ProgramReport :=
  structured {name := "make", spec := .ok (some (reportSchema true))} "ProgramReport" readProgram

/-<proposition>carry additional instructions and their history-/
def instruction [Prompt α] (extra : α) : Command Result :=
  simple {name := "instruction", context := origin extra, parameters := Std.HashMap.ofList [("extra",text extra)]} "Result" pure

/-<proposition>attach a conversation without changing the payload type-/
def inSession (chat : Session) (command : Command α) : Command α :=
  {command with chats := chat :: command.chats}

/-<proposition>continue a conversation using its saved handle-/
def resume (chat : Session) : Command Reply :=
  inSession chat (simple {name := "resume"} "Reply" fun raw => pure ⟨raw.text⟩)

/-<!security-check>allow permission bypass only by explicit request-/
def yolo (command : Command α) := {command with bypass := true}

/-<proposition>read a local file without invoking codex-/
def load (path : Path) : Command LoadedFile :=
  ⟨[{name := "load", file := some (.read path)}],"LoadedFile",fun _ =>
    pure fun result => ⟨(result.origin.head?.map Origin.inputText).getD path,result.text⟩,
    fun _ raw => raw, [], false⟩

/-<proposition>base the receipt on the committed contents-/
private def writeCommand (name path : String) (op : FileOperation) (mode : WriteMode) : Command FileWrite :=
  ⟨[{name, file := some op}],"FileWrite",fun _ => pure fun committed =>
    let node := committed.origin.head?
    let size := (node.map fun entry => entry.outputText.utf8ByteSize).getD 0
    ⟨(node.map Origin.inputText).getD path,mode,size⟩,fun _ raw => raw,[],false⟩

/-<proposition>save with the specified file format-/
def exportAs (target : Format) (path : Path) :=
  writeCommand "export" path (.save path target) (.exported target)

/-<proposition>infer the format and default to html-/
def «export» (path : Path) : Command FileWrite :=
  let extension := (System.FilePath.mk path).extension.map String.toLower
  let target : Format := match extension with
    | some "txt" => .plain | some "md" => .markdown | some "json" => .json
    | some "lean" => .lean4 | some "py" => .python | some "js" => .javaScript
    | some "hs" => .haskell | _ => .html
  exportAs target (if extension.isNone then path ++ ".html" else path)

/-<proposition>replace an existing file after validation-/
def update (path : Path) := writeCommand "update" path (.edit path false) .replaced

/-<proposition>add generated content after the existing text-/
def append (path : Path) := writeCommand "append" path (.edit path true) .appended

/-<proposition>validate both sides and keep the left result type-/
def together (left : Command α) (right : Command β) : Command α :=
  let decode := fun raw => do
    let payload ← left.decode raw
    discard (right.decode raw)
    return payload
  ⟨left.parts ++ right.parts,left.typeName,decode,left.canonical,left.chats ++ right.chats,
    left.bypass || right.bypass⟩

scoped infixl:65 " <+> " => together

/-<proposition>select combined settings for multiple instructions-/
def Command.name (command : Command α) : String :=
  match command.parts with
  | [part] => part.name
  | _ => "combine"

/-<proposition>reject incompatible response schemas before execution-/
def schema (command : Command α) : Checked (Option Json) := do
  let mut selected := none
  for part in command.parts do
    if let some spec ← part.spec then
      if let some previous := selected then ensure (previous == spec) "Conflicting output schemas"
      selected := some spec
  return selected

/-<proposition>check model output without constructing file receipts-/
def validate [Prompt β] (command : Command α) (input : β) : Checked α := do
  discard (schema command)
  ensure (!command.parts.any fun part => part.file.isSome) "File operations require run"
  let raw := toResult input
  return (← command.decode raw) raw

/-<proposition>render the command without starting a process-/
def prompt [Prompt β] (cfg : Config) (command : Command α) (input : β) : Checked String := do
  discard (schema command)
  renderParts cfg command.parts (text input)

/-<proposition>show the output type prompt and implementation locally-/
def info (cfg : Config) (command : Command α) : Output Formatted :=
  let message := (prompt cfg command "{{input}}").toOption.getD "Requires file preparation"
  let declarations := ((include_str "Command.lean").replace "\r\n" "\n").splitOn "\n\n"
  let requested := command.parts.map Part.name
  let definitions := requested ++ ["validate", "structured"] ++
    (if requested.contains "jeff" then ["jeffAs"] else []) ++
    (if requested.contains "export" then ["«export»"] else [])
  let relevant := declarations.filter fun block =>
    definitions.any fun name => block.contains ("def " ++ name ++ " ")
  let source := String.intercalate "\n\n" relevant
  let names := String.intercalate " + " (command.parts.map Part.name)
  let body := "## Commander4 command info\n\n" ++ names ++ " → Output " ++ command.typeName ++
    "\n\n```text\n" ++ message ++ "\n```\n\n```lean\n" ++ source ++ "\n```"
  ⟨⟨body,"markdown"⟩,toResult body⟩

/- IO -/

/-<proposition>serialize session turns and validate before committing edits-/
private def runCommand (cfg : Config) (command : Command α) (input : Result) : RunM (Output α) := do
  let spec ← fromCheck (schema command)
  let keys := (command.name :: command.parts.map Part.name).eraseDups
  let opts := cfg.resolve keys
  let chat := command.chats.head?
  if let some handle := chat then
    unless command.chats.all (fun other => handle.identity == other.identity) do
      throw (.configurationError "Conflicting sessions")
  let perform : RunM (Output α) := do
    if let [part] := command.parts then
      if let some op := part.file then
        if part.name == "load" || part.name == "export" then
          let result ← localFile op input
          let decode ← fromCheck (command.decode result)
          return ⟨decode result,result⟩
    let (parts, edits) ← prepare command.parts
    let raw ← request cfg opts chat command.bypass command.name parts input spec
    let decode ← fromCheck (command.decode raw) .invalidResult
    let rendered := command.canonical (decode raw) raw
    let committed ← commitEdits edits rendered
    let firstIsEdit := command.parts.head?.any fun part => part.file.isSome
    let result := if firstIsEdit then committed else {rendered with origin := committed.origin}
    return ⟨decode committed,result⟩
  let output ← match chat with
    | none => perform
    | some handle => handle.lock.atomically do perform
  if opts.stream.getD true then IO.println (resultMarkdown output)
  return output

/-<proposition>return structured failures with their diagnostics-/
def runChecked [Prompt β] (cfg : Config) (command : Command α) (input : β) :
    IO (Except CommanderError (Output α)) := do
  try (runCommand cfg command (toResult input)).run
  catch e => return .error (.ioError e.toString)

/-<proposition>raise failed commands as input output errors-/
def run [Prompt β] (cfg : Config) (command : Command α) (input : β) : IO (Output α) := do
  match ← runChecked cfg command input with
  | .ok output => return output
  | .error err => throw (IO.userError (reprStr err))

end Commander4
