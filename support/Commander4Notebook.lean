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

/-<proposition>store and display the latest typed value-/
def Cell.capture [Prompt β] (cell : Cell (Output α)) (command : Command α) (input : β) : IO Unit := do
  let result ← runcmd command input
  cell.put result
  display result

end Notebook
