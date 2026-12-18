import Commander4.Config

namespace TestEnv
open Lake.Toml

/-
<?why>report observable failures without a live model
<?what>shared lean test helpers
<?how>read fixture fields and count successful assertions
-/

/- Pure code -/

structure Counts where
  passed : Nat := 0
  failed : Nat := 0

abbrev Suite := IO.Ref Counts

/- IO -/

/-<proposition>read a required text fixture-/
def field (row : Table) (key : String) : IO String := do
  let some (.string _ value) := row.find? key.toName | throw (IO.userError s!"Missing {key}")
  return value

/-<proposition>require at least one case-/
def cases (table : Table) (key : String) : IO (List Table) := do
  let some (.array _ entries) := table.find? key.toName | throw (IO.userError s!"Missing {key}")
  if entries.isEmpty then throw (IO.userError "No cases")
  entries.toList.mapM fun
    | .table _ row => pure row
    | _ => throw (IO.userError "Expected a table")

/-<proposition>count only completed checks-/
def check (suite : Suite) (label : String) (ok : Bool) : IO Unit := do
  if ok then suite.modify fun counts => {counts with passed := counts.passed + 1}
  else
    IO.eprintln s!"FAIL {label}"
    suite.modify fun counts => {counts with failed := counts.failed + 1}

/-<proposition>return a nonzero exit status for failures-/
def report (suite : Suite) : IO UInt32 := do
  let counts ← suite.get
  IO.println s!"{counts.passed}/{counts.passed+counts.failed} passed, {counts.failed} failed, 0 skipped"
  return if counts.failed == 0 && counts.passed > 0 then 0 else 1

end TestEnv
