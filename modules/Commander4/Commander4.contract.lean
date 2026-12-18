import «Commander4.spec»

namespace Commander4

/-
<?why>protect callers from invalid responses and stale edits
<?what>library guarantees at the codex terminal and file boundaries
<?how>relate command inputs to observable outputs and state transitions
-/

/- Pure code -/

/-<contract>{trim 0} -> {configuration error before execution}-/
def ValidCount (requested : Int) : Prop :=
  0 < requested

/-<contract>{resume blue} -> {blue with previous history}-/
def ResumeTurn (requested : SessionId) (previous current : Turn) : Prop :=
  let retained : Prop := ∀ parent ∈ previous.result.origin, ∃ node ∈ current.result.origin, parent ∈ node.parents
  SameSession requested current ∧ retained

/-<contract>{trim 3 after three failed retries} -> {four attempts with last reply}-/
def Exhausted (limits : Limits) (limit : WordLimit) (wordCount attempts : Length) : Prop :=
  let oversized : Prop := limit.val < wordCount
  let allAttemptsUsed : Prop := attempts = limits.trimRetries.val + 1
  oversized ∧ allAttemptsUsed

/-<contract>{answer combined with update on invalid json} -> {no write}-/
def EditRejected (edit : EditState) : Prop :=
  let rejected : Prop := edit.validated = false ∨ edit.original ≠ edit.beforeWrite
  rejected → edit.committed = false

/-<contract>{export of héllo as plain text} -> {six bytes}-/
def ReceiptSize (contents : String) (writtenBytes : Length) : Prop :=
  writtenBytes = contents.utf8ByteSize

/-<contract>{codex exec with empty last message} -> {invalid result}-/
def HasFinalMessage (turn : Turn) : Prop :=
  turn.result.text ≠ ""

/- IO -/

end Commander4
