import Lean.Data.Json

namespace Commander4

/-
<?why>keep typed model replies traceable across commands
<?what>lean library for prompts sessions assessments and local files
<?how>validate codex terminal responses before returning data or writing files
-/

/- Pure code -/

abbrev Length := Nat

abbrev Timestamp := Nat

abbrev Path := String

abbrev SessionId := String

abbrev Arguments := List String

abbrev WordLimit := {words : Length // 0 < words}

abbrev Count := {rows : Length // 0 < rows}

structure Limits where
  trimRetries : {value : Length // value = 3}
  referenceHops : {value : Length // value = 256}
  derivedDepth : {value : Length // value = 64}

structure Origin where
  operation : String
  inputText : String
  outputText : String
  arguments : Arguments
  workingDirectory : Option Path
  createdAt : Option Timestamp
  parents : List Origin
  deriving Lean.ToJson, Lean.FromJson, Repr, BEq

abbrev Origins := List Origin

structure Result where
  text : String
  origin : Origins
  deriving Lean.ToJson, Lean.FromJson, Repr, BEq

inductive Format where
  | html | plain | markdown | json | lean4 | python | javaScript | haskell
  deriving BEq, Repr

inductive WriteMode where
  | exported (target : Format)
  | replaced
  | appended
  deriving BEq, Repr

inductive Importance where
  | low | med | high | crucial
  deriving BEq, Repr

inductive Confidence where
  | low | med | high
  deriving BEq, Repr

inductive Completion where
  | done | partialSuccess | blocked
  deriving BEq, Repr

inductive CheckOutcome where
  | passed | failed | notRun
  deriving BEq, Repr

inductive CommanderError where
  | configurationError (detail : String)
  | invalidResult (detail : String)
  | executionError (exitCode : UInt32) (detail : String)
  | trimLimitExceeded (limit : WordLimit) (attempts : Length) (last : Result)
  | trimRetryUnavailable (last : Result)
  | fileChanged (path : Path)
  | ioError (detail : String)
  deriving Repr

structure Turn where
  sessionId : Option SessionId
  result : Result
  workingDirectory : Path

structure EditState where
  original : Option String
  beforeWrite : Option String
  validated : Bool
  committed : Bool

/-<proposition>only complete responses within the limit succeed-/
def WithinLimit (limit : WordLimit) (wordCount : Length) : Prop :=
  wordCount ≤ limit.val

/-<proposition>retry oversized responses while the budget and session allow it-/
def CanRetry (limits : Limits) (limit : WordLimit) (wordCount retries : Length) (turn : Turn) : Prop :=
  let oversized : Prop := limit.val < wordCount
  let remaining : Prop := retries < limits.trimRetries.val
  let resumable : Prop := turn.sessionId.isSome
  oversized ∧ remaining ∧ resumable

/-<!security-check>prevent replies from crossing conversation boundaries-/
def SameSession (requested : SessionId) (turn : Turn) : Prop :=
  turn.sessionId = some requested

/-<proposition>edits require valid output and unchanged input-/
def SafeEdit (edit : EditState) : Prop :=
  let unchanged : Prop := edit.original = edit.beforeWrite
  let ready : Prop := edit.validated ∧ unchanged
  edit.committed → ready

/- IO -/

structure Transport where
  execute : Arguments → String → IO (Except CommanderError Turn)

end Commander4
