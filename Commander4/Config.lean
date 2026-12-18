import Lake.Toml.Load
import «Commander4.spec»

namespace Commander4
open Lake.Toml

/-
<?why>keep prompts and model options editable
<?what>typed settings for the library and notebook
<?how>parse toml and apply explicit overrides last
-/

/- Pure code -/

abbrev Bindings := Std.HashMap String String

structure Options where
  executable : Option String := none
  executableArgs : Arguments := []
  env : Array (String × Option String) := #[]
  model : Option String := none
  reasoningEffort : Option String := none
  directory : Option String := none
  sandbox : Option String := none
  outputSchema : Option String := none
  stream : Option Bool := none
  yolo : Option Bool := none
  extraArgs : Arguments := []
  deriving Inhabited

/-<proposition>inherit all unspecified settings-/
def defaults : Options := {}

structure Settings where
  options : Options := {}
  templates : Std.HashMap String String := {}
  deriving Inhabited

structure Config where
  global : Options := {}
  commands : Std.HashMap String Settings := {}
  overrides : Options := {}
  deriving Inhabited

/-<proposition>apply overrides without mutating the original settings-/
def configure (opts : Options) (cfg : Config) := { cfg with overrides := opts }

/-<proposition>suppress automatic display of final answers-/
def quiet (cfg : Config) := { cfg with overrides.stream := some false }

/-<proposition>look up settings by command name-/
def Config.get (cfg : Config) (k : String) := cfg.commands[k]?.getD {}

/-<proposition>keep later options and preserve argument order-/
def Options.overlay (a b : Options) : Options := {
  executable := b.executable <|> a.executable
  executableArgs := a.executableArgs ++ b.executableArgs
  env := a.env ++ b.env
  model := b.model <|> a.model
  reasoningEffort := b.reasoningEffort <|> a.reasoningEffort
  directory := b.directory <|> a.directory
  sandbox := b.sandbox <|> a.sandbox
  outputSchema := b.outputSchema <|> a.outputSchema
  stream := b.stream <|> a.stream
  yolo := b.yolo <|> a.yolo
  extraArgs := a.extraArgs ++ b.extraArgs
}

/-<proposition>encode options as individual arguments-/
def optionsArgs (opts : Options) : List String :=
  let pair := fun (key : String) (value : Option String) => value.toList.flatMap fun v => [key,v]
  pair "--model" opts.model ++ pair "--sandbox" opts.sandbox ++ pair "--cd" opts.directory ++
    pair "-c" (opts.reasoningEffort.map fun effort => "model_reasoning_effort=" ++ (Lean.Json.str effort).compress) ++
    opts.extraArgs ++ pair "--output-schema" opts.outputSchema

/-<proposition>apply global then command then caller options-/
def Config.resolve (cfg : Config) (keys : List String) :=
  let layers := [cfg.global] ++ keys.map (fun key => (cfg.get key).options) ++ [cfg.overrides]
  let merged := layers.foldl Options.overlay defaults
  { merged with
    model := none
    sandbox := none
    directory := none
    reasoningEffort := none
    outputSchema := none
    extraArgs := layers.flatMap optionsArgs }

/-<proposition>substitute each placeholder once-/
def renderTemplate (template : String) (bindings : Bindings) : Except String String := do
  let first :: rest := template.splitOn "{{" | return ""
  let mut out := first
  for part in rest do
    let key :: tail := part.splitOn "}}" | throw "Unclosed template placeholder"
    if tail.isEmpty then throw "Unclosed template placeholder"
    let some s := bindings[key]? | throw s!"Unknown template placeholder {key}"
    out := out ++ s ++ String.intercalate "}}" tail
  return out

/-<proposition>require the requested command template-/
def Config.render (cfg : Config) (name key : String) (bindings : Bindings) :
    Except String String := do
  let some template := (cfg.get name).templates[key]?
    | throw s!"Missing {key} in [commands.{name}]"
  renderTemplate template bindings

/- IO -/

/-<proposition>report parsing errors with their source location-/
def readToml (path : String) : IO Table := do
  let ctx := Lean.Parser.mkInputContext (← IO.FS.readFile path) path
  match ← (Lake.Toml.loadToml ctx).toBaseIO with
  | .ok t => return t
  | .error log =>
    let messages ← log.toList.mapM fun msg => msg.toString
    throw (IO.userError (String.intercalate "\n" messages))

/-<proposition>reread the named input for each notebook lookup-/
def notebookPrompt (key : String) (path := "notebook.toml") : IO String := do
  let some (.string _ s) := (← readToml path).find? key.toName
    | throw (IO.userError s!"Missing string {key} in {path}")
  return s

/-<proposition>reject unknown settings and invalid value types-/
private def settings (t : Table) : IO Settings := do
  let mut opts : Options := {}
  let mut templates : Std.HashMap String String := {}
  for (key,val) in t.items do
    let k := key.toString
    match k, val with
    | "executable", .string _ s => opts := { opts with executable := some s }
    | "model", .string _ s => opts := { opts with model := some s }
    | "sandbox", .string _ s => opts := { opts with sandbox := some s }
    | "reasoning_effort", .string _ s => opts := { opts with reasoningEffort := some s }
    | "directory", .string _ s => opts := { opts with directory := some s }
    | "output_schema", .string _ s => opts := { opts with outputSchema := some s }
    | "stream", .boolean _ b => opts := { opts with stream := some b }
    | "yolo", .boolean _ b => opts := { opts with yolo := some b }
    | "args", .array _ xs =>
      let args ← xs.toList.mapM fun
        | .string _ s => pure s
        | _ => throw (IO.userError "args must be strings")
      opts := { opts with extraArgs := args }
    | "prompt", .string _ s | "combine_prompt", .string _ s | "retry_prompt", .string _ s =>
      templates := templates.insert k s
    | _, _ => throw (IO.userError s!"Unknown setting or wrong type: {k}")
  return ⟨opts,templates⟩

/-<proposition>accept only known command sections-/
def loadConfig (path := "config.toml") : IO Config := do
  let mut cfg : Config := {}
  let commands := ["call","answer","trim","rubric","judge","cherrypicker","format","jeff",
    "jsonify","act","make","combine","update","append"]
  for (key,v) in (← readToml path).items do
    match key.toString, v with
    | "defaults", .table _ t => cfg := { cfg with global := (← settings t).options }
    | "commands", .table _ t =>
      for (name,sec) in t.items do
        let .table _ fields := sec | throw (IO.userError s!"Expected table for {name}")
        unless commands.contains name.toString do throw (IO.userError s!"Unknown command {name}")
        cfg := { cfg with commands := cfg.commands.insert name.toString (← settings fields) }
    | _, _ => throw (IO.userError s!"Unknown section or wrong type: {key}")
  return cfg

end Commander4
