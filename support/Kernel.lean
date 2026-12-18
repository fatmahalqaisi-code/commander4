import Lean.Elab.Frontend

open Lean

/-
<?why>keep one lean environment across notebook cells
<?what>local command loop for the jupyter adapter
<?how>process each cell and retain successful declarations
-/

/- Pure code -/

/-<proposition>send one json response per cell-/
private def response (ok : Bool) (messages : List String) : String :=
  (Json.mkObj [("ok",toJson ok), ("output",toJson (String.intercalate "\n" messages))]).compress

/- IO -/

/-<proposition>preserve definitions only after successful elaboration-/
unsafe def main : IO Unit := do
  initSearchPath (← findSysroot)
  enableInitializersExecution
  let env ← importModules #[{module := `Commander4Notebook}] {} (loadExts := true)
  let mut state := Elab.Command.mkState (env.setMainModule `NotebookSession) {} {}
  let stdin ← IO.getStdin
  let stdout ← IO.getStdout
  repeat
    let line ← stdin.getLine
    if line.isEmpty then break
    try
      let code ← IO.ofExcept (Json.parse line >>= Json.getStr?)
      let ctx := Parser.mkInputContext (code ++ "\n") "<cell>"
      let next ← Elab.IO.processCommands ctx {} {state with messages := {}}
      let log := next.commandState.messages
      let messages ← log.toList.mapM fun msg => msg.data.toString
      if !log.hasErrors then state := next.commandState
      stdout.putStrLn (response (!log.hasErrors) messages)
    catch e =>
      stdout.putStrLn (response false [toString e])
    stdout.flush
