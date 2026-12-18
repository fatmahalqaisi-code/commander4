import Commander4.Derive

open Lean
namespace Commander4

/-
<?why>keep model output consistent with the supplied evidence
<?what>typed assessments selections and work reports
<?how>check domain constraints and calculate exact scores locally
-/

/- Pure code -/

structure Criterion where private mk ::
  criterion : String
  question : String
  importance : Importance
  deriving BEq, Repr

abbrev Criteria := List Criterion

structure Rubric where private mk ::
  criteria : Criteria
  deriving Repr

structure JudgedCriterion where private mk ::
  judgedCriterion : Criterion
  verdict : Option Bool
  confidence : Confidence
  deriving Repr

abbrev Judgment := List JudgedCriterion

structure Assessment where private mk ::
  judgments : Judgment
  deriving Repr

structure Position where
  row : Nat
  word : Nat
  deriving ToJson, FromJson, BEq, Repr

structure Excerpt where private mk ::
  start : Position
  finish : Position
  excerptText : String
  deriving BEq, Repr

structure Selection where private mk ::
  excerpts : List Excerpt
  deriving BEq, Repr

structure Check where private mk ::
  name : String
  outcome : CheckOutcome
  evidence : String
  deriving Repr

structure ActionReport where private mk ::
  status : Completion
  summary : String
  changes : List String
  checks : List Check
  blockers : List String
  deriving Repr

structure Artifact where
  path : Path
  language : String
  deriving FromJson, Repr

structure ProgramReport where private mk ::
  status : Completion
  summary : String
  artifacts : List Artifact
  run : List String
  checks : List Check
  blockers : List String
  deriving Repr

/-<proposition>recognize whitespace in source text-/
def whitespace (c : Char) : Bool :=
  c.isWhitespace || [11,12,160,5760,8239,8287,12288].contains c.toNat ||
    (8192 ≤ c.toNat && c.toNat ≤ 8202)

/-<proposition>ignore empty spans when counting words-/
def words (s : String) := (s.splitToList whitespace).filter fun word => !word.isEmpty

/-<proposition>require meaningful text for identity fields-/
private def nonempty (j : Json) (k : String) : Checked String := do
  let s ← j.getObjValAs? String k
  ensure (!(words s).isEmpty) s!"Expected nonempty {k}"
  return s

/-<proposition>decode the original criterion and its importance-/
private def readCriterion (j : Json) : Checked Criterion := do
  let importance ← match ← nonempty j "importance" with
    | "low" => pure Importance.low
    | "med" => pure .med
    | "high" => pure .high
    | "crucial" => pure .crucial
    | _ => throw "Invalid importance"
  return ⟨← nonempty j "criteria", ← nonempty j "question", importance⟩

/-<proposition>enforce distinct names and the requested count-/
def readRubric (count : Nat) (j : Json) : Checked Rubric := do
  let rows ← (← j.getObjValAs? (List Json) "criteria").mapM readCriterion
  ensure (count > 0 && rows.length == count) "Wrong rubric row count"
  ensure ((rows.map Criterion.criterion).eraseDups.length == count) "Duplicate criteria"
  return ⟨rows⟩

/-<proposition>preserve every rubric row in its original order-/
def readAssessment (expected : Option Criteria) (j : Json) : Checked Assessment := do
  let rows ← j.getObjValAs? (List Json) "criteria"
  let judged ← rows.mapM fun row => do
    let confidence ← match ← nonempty row "confidence" with
      | "low" => pure Confidence.low
      | "med" => pure .med
      | "high" => pure .high
      | _ => throw "Invalid confidence"
    return JudgedCriterion.mk (← readCriterion row) (← row.getObjValAs? (Option Bool) "answer") confidence
  ensure (!judged.isEmpty) "Empty judgment"
  if let some criteria := expected then
    ensure (judged.map JudgedCriterion.judgedCriterion == criteria) "Changed rubric identity or order"
  return ⟨judged⟩

/-<proposition>measure exact scores in hundred thousandths-/
def scoreUnits (row : JudgedCriterion) : Nat :=
  let importance := match row.judgedCriterion.importance with
    | .low => 30 | .med => 50 | .high => 80 | .crucial => 100
  let confidence := match row.confidence with
    | .low => 33 | .med => 66 | .high => 99
  let answer := match row.verdict with
    | some true => 2 | none => 1 | some false => 0
  importance * confidence * answer * 5

/-<proposition>return the exact decimal row score-/
def score (row : JudgedCriterion) : JsonNumber := ⟨scoreUnits row, 5⟩

/-<proposition>round the average once to twelve places with ties to even-/
def totalScore (assessment : Assessment) : JsonNumber :=
  let count := assessment.judgments.length
  let scaled := (assessment.judgments.map scoreUnits).sum * 10^7
  let quotient := scaled / count
  let twiceRemainder := 2 * (scaled % count)
  let roundUp := twiceRemainder > count || (twiceRemainder == count && quotient % 2 == 1)
  ⟨if roundUp then quotient + 1 else quotient, 12⟩

/-<proposition>store calculated scores alongside the original judgments-/
def assessmentJson (assessment : Assessment) : Json :=
  let rows := assessment.judgments.map fun row =>
    let item := row.judgedCriterion
    let importance := match item.importance with
      | .low => "low" | .med => "med" | .high => "high" | .crucial => "crucial"
    let confidence := match row.confidence with
      | .low => "low" | .med => "med" | .high => "high"
    Json.mkObj [("criteria", .str item.criterion), ("question", .str item.question),
      ("importance", .str importance), ("confidence", .str confidence),
      ("answer", toJson row.verdict), ("score", .num (score row))]
  Json.mkObj [("criteria", toJson rows), ("total", .num (totalScore assessment))]

/-<proposition>accept a text value-/
def stringSchema := typeSchema "string"

/-<proposition>allow unknown answers as null-/
def answerSchema := Json.mkObj [("type", toJson ["boolean","null"])]

/-<proposition>request a fixed number of rubric or judgment rows-/
def criteriaSchema (count : Nat) (judged : Bool) :=
  let fields := [("criteria", stringSchema), ("question", stringSchema),
    ("importance", enumSchema ["low","med","high","crucial"])]
  let extra := if judged then [("answer",answerSchema),("confidence",enumSchema ["low","med","high"])] else []
  let rows := arraySchema (objectSchema (fields ++ extra))
  objectSchema [("criteria",(rows.setObjVal! "minItems" (toJson count)).setObjVal! "maxItems" (toJson count))]

/-<proposition>require two positions and exact source text-/
def selectionSchema :=
  let position := objectSchema [("row", typeSchema "integer"), ("word", typeSchema "integer")]
  objectSchema [("excerpts", arraySchema (objectSchema [
    ("start",position),("end",position),("text",stringSchema)]))]

/-<proposition>show one based word coordinates including blank lines-/
def indexed (context : String) : String :=
  let lines := (context.splitOn "\n").zipIdx 1
  String.join (lines.map fun (line,row) =>
    let tokens := ((words line).zipIdx 1).map fun (word,col) => s!"[{col}]{word}"
    s!"{row}: " ++ String.intercalate " " tokens ++ "\n")

/-<proposition>map each position to its character range-/
private def offsets (context : String) : Std.HashMap (Nat × Nat) (Nat × Nat) := Id.run do
  let mut positions := {}
  let mut offset := 0
  for (line,row) in (context.splitOn "\n").zipIdx 1 do
    let mut column := 0
    let mut start := none
    for c in (line.push '\n').toList do
      if whitespace c then
        if let some first := start then
          positions := positions.insert (row,column) (first,offset)
          start := none
      else if start.isNone then
        column := column + 1
        start := some offset
      offset := offset + 1
  return positions

/-<proposition>match inclusive coordinates against the original spacing-/
def readSelection (context : String) (j : Json) : Checked Selection := do
  let spans := offsets context
  let rows ← j.getObjValAs? (List Json) "excerpts"
  let excerpts ← rows.mapM fun row => do
    let start ← row.getObjValAs? Position "start"
    let finish ← row.getObjValAs? Position "end"
    let some (first,_) := spans[(start.row,start.word)]? | throw "Invalid start position"
    let some (_,last) := spans[(finish.row,finish.word)]? | throw "Invalid end position"
    let excerpt ← row.getObjValAs? String "text"
    let source := ((context.drop first).take (last-first)).toString
    ensure (first < last && source == excerpt) "Excerpt does not match source"
    return Excerpt.mk start finish excerpt
  return ⟨excerpts⟩

/-<proposition>distinguish changed files from program artifacts-/
def reportSchema (program : Bool) : Json :=
  let checks := arraySchema (objectSchema [("name",stringSchema),("evidence",stringSchema),
    ("outcome",enumSchema ["passed","failed","not_run"])])
  let common := [("status",enumSchema ["done","partial","blocked"]),("summary",stringSchema),
    ("checks",checks),("blockers",arraySchema stringSchema)]
  let artifact := objectSchema [("path",stringSchema),("language",stringSchema)]
  let extra := if program then [("artifacts",arraySchema artifact),("run",arraySchema stringSchema)]
    else [("changes",arraySchema stringSchema)]
  objectSchema (common ++ extra)

/-<proposition>require evidence for every executed check-/
private def readReport (j : Json) : Checked (Completion × List Check) := do
  let status ← match ← nonempty j "status" with
    | "done" => pure Completion.done
    | "partial" => pure .partialSuccess
    | "blocked" => pure .blocked
    | _ => throw "Invalid completion"
  let checks ← (← j.getObjValAs? (List Json) "checks").mapM fun row => do
    let outcome ← match ← nonempty row "outcome" with
      | "passed" => pure CheckOutcome.passed
      | "failed" => pure .failed
      | "not_run" => pure .notRun
      | _ => throw "Invalid check outcome"
    let evidence ← row.getObjValAs? String "evidence"
    ensure (outcome == .notRun || !(words evidence).isEmpty) "Missing check evidence"
    return Check.mk (← nonempty row "name") outcome evidence
  return (status,checks)

/-<proposition>decode a report of completed actions-/
def readAction (j : Json) : Checked ActionReport := do
  let (status,checks) ← readReport j
  return ⟨status, ← nonempty j "summary", ← j.getObjValAs? _ "changes", checks, ← j.getObjValAs? _ "blockers"⟩

/-<proposition>reject artifacts without a path or language-/
def readProgram (j : Json) : Checked ProgramReport := do
  let (status,checks) ← readReport j
  let artifacts ← j.getObjValAs? (List Artifact) "artifacts"
  for artifact in artifacts do
    ensure (!(words artifact.path).isEmpty && !(words artifact.language).isEmpty) "Invalid artifact"
  return ⟨status, ← nonempty j "summary", artifacts, ← j.getObjValAs? _ "run", checks, ← j.getObjValAs? _ "blockers"⟩

/- IO -/

end Commander4
