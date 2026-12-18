import Commander4

namespace Notebook
open Commander4

/-
<?why>reuse typed values between notebook cells
<?what>session scoped storage and markdown display
<?how>keep each value in memory until the kernel restarts
-/

/- Pure code -/

structure Cell (α : Type) where
  ref : IO.Ref (Option α)

instance : Nonempty (Cell α) := by
  obtain ⟨ref⟩ := (inferInstance : Nonempty (IO.Ref (Option α)))
  exact ⟨⟨ref⟩⟩

/-<proposition>restrict browser requests to a single HTTPS origin-/
def websiteOrigin (url : String) : Except String String := do
  unless url.startsWith "https://" do throw "Use an HTTPS website URL"
  let host := ((url.drop 8).takeWhile fun (c : Char) => !"/?#".contains c).toString
  let labels := host.splitOn "."
  let valid := labels.all fun part =>
    !part.isEmpty && part.toList.all fun c => c.isAlphanum || c == '-'
  unless valid && labels.length > 1 && (labels.getLast?.getD "").toList.all Char.isAlpha do
    throw "Use a public domain without credentials or a port"
  return "https://" ++ host.toLower

/- IO -/

/-<proposition>start with an empty cell-/
def newCell : IO (Cell α) := do
  return ⟨← IO.mkRef none⟩

/-<proposition>require the earlier cell to have run-/
def Cell.get (cell : Cell α) : IO α := do
  let some value ← cell.ref.get | throw (IO.userError "Run the earlier cell first")
  return value

/-<proposition>replace the current value-/
def Cell.put (cell : Cell α) (value : α) : IO Unit := cell.ref.set (some value)

initialize config : Cell Config ← newCell

initialize pitch : Cell (Output Reply) ← newCell

initialize website : Cell String ← newCell

initialize webChat : Cell Session ← newCell

initialize page : Cell (Output Reply) ← newCell

initialize evidence : Cell (Output Selection) ← newCell

initialize rub : Cell (Output Rubric) ← newCell

initialize assessment : Cell (Output Assessment) ← newCell

initialize structurePlan : Cell (Output Reply) ← newCell

initialize generatedSchema : Cell (Output Lean.Json) ← newCell

/-<proposition>use the settings loaded by the first cell-/
def runcmd [Prompt β] (command : Command α) (input : β) : IO (Output α) := do
  run (← config.get) command input

/-<proposition>render the output as markdown-/
def display [Prompt α] (result : α) : IO Unit :=
  IO.println (resultMarkdown result)

/-<proposition>display one response-/
def showCmd [Prompt β] (command : Command α) (input : β) : IO Unit := do
  display (← runcmd command input)

/-<proposition>load the editable settings once at the start of the notebook-/
def startNotebook : IO Unit := do
  let cfg ← loadConfig
  config.put (quiet cfg)

/-<proposition>save and display a result without repeating the command-/
def Cell.save (cell : Cell (Output α)) (result : Output α) : IO Unit := do
  cell.put result
  display result

/-<proposition>run and save a command in one step for existing notebooks-/
def Cell.capture [Prompt β] (cell : Cell (Output α)) (command : Command α) (input : β) : IO Unit := do
  cell.save (← runcmd command input)

/-<proposition>offer an isolated browser on the selected origin when installed-/
def researchConfig (cfg : Config) (url : String) : IO Config := do
  let script ← absolute "support/browser/node_modules/@playwright/mcp/cli.js"
  unless ← (System.FilePath.mk script).pathExists do return cfg
  let site ← IO.ofExcept (websiteOrigin url)
  let args := [script, "--headless", "--isolated", "--browser", "chrome",
    "--block-service-workers", "--allowed-origins", site]
  let server := "mcp_servers.research_browser={command=\"node\",args=" ++ (Lean.toJson args).compress ++
    ",enabled_tools=[\"browser_navigate\",\"browser_snapshot\"],tools={browser_navigate={approval_mode=\"approve\"}}}"
  let opts := cfg.overrides
  return configure {opts with extraArgs := opts.extraArgs ++ ["-c", server]} cfg

/-<proposition>keep the chat and its dependent results tied to one website-/
def researchWebsite (url : String) : IO Unit := do
  webChat.ref.set none
  page.ref.set none
  evidence.ref.set none
  rub.ref.set none
  assessment.ref.set none
  structurePlan.ref.set none
  generatedSchema.ref.set none
  let instructions ← notebookPrompt "inspect_website"
  let cfg ← researchConfig (← config.get) url
  let chat ← session
  let result ← run cfg (resume chat) (instructions ++ "\nWebsite: " ++ url)
  if (text result).trimAsciiStart.startsWith "Cant:" then throw (IO.userError (text result))
  website.put url
  webChat.put chat
  page.save result

/-<proposition>reuse the website conversation for a follow-up command-/
def askWebsite [Prompt β] (command : Command α) (input : β) : IO (Output α) := do
  let chat ← webChat.get
  runcmd (inSession chat command) input

/-<proposition>review the same website against the same task in both scoring cells-/
def Cell.review (cell : Cell (Output α)) (command : Command α) : IO Unit := do
  let chat ← webChat.get
  let url ← website.get
  let task ← notebookPrompt "website_task"
  let cfg ← researchConfig (← config.get) url
  let result ← run cfg (inSession chat command) (task ++ "\nWebsite: " ++ url)
  cell.save result

/-<proposition>use the stored research as evidence for a named prompt-/
def fromPage (command : Command α) (prompt : String) : IO (Output α) := do
  let notes ← page.get
  let instructions ← notebookPrompt prompt
  askWebsite command (joinText notes instructions)

end Notebook
