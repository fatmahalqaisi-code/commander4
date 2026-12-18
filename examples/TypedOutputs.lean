import Commander4

open Commander4

/-
<?why>demonstrate typed model responses
<?what>a project record and scored assessment
<?how>derive the record schema and inspect the decoded values
-/

/- Pure code -/

structure Project where
  projectName : String
  homepage : Option String
  features : List String
  deriving Lean.FromJson, ToJSONSchema, Repr

/-<proposition>keep the transaction identifier as text-/
def transaction := Lean.Json.mkObj [
  ("amount", .num ⟨123456789012345678901,4⟩),
  ("transactionId", .str "900021124124121213")]

/- IO -/

/-<proposition>inspect decisions scores and structured output-/
def workflow (cfg : Config) : IO Unit := do
  IO.println (encodeJSON transaction)
  let decision ← run cfg answer "Is 2 + 2 equal to 4?"
  IO.println (match decision.value with | some true => "yes" | some false => "no" | none => "uncertain")
  let rub ← run cfg (rubric 3) "A local reading tracker that adds books and records completion."
  let review := judge rub <+> trim 200 <+> format "markdown"
  let assessment ← run cfg review "Adding books is tested. Completion is not implemented."
  IO.println (totalScore assessment.value)
  for row in assessment.value.judgments do IO.println (repr row.verdict)
  let spec ← IO.ofExcept (schemaFor Project)
  IO.println spec.compress
  let project ← run cfg (jeffAs Project) "Project name is Reading Tracker. Homepage unknown, no features specified."
  IO.println (repr project.value)
  let receipt ← run cfg («export» "results/typed-assessment.json") assessment
  IO.println (receipt.value.writtenPath, receipt.value.writtenBytes)

/-<proposition>run the example with project settings-/
def main : IO Unit := do
  workflow (← loadConfig "config.toml")
