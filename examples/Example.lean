import Commander4

open Commander4

/-
<?why>demonstrate command composition
<?what>a short markdown reply saved to disk
<?how>combine the instructions before executing once
-/

/- Pure code -/

/-<proposition>keep a direct reply within one hundred words-/
def brief := call <+> trim 100 <+> format "markdown"

/- IO -/

/-<proposition>run the request and export its result-/
def main : IO Unit := do
  let cfg ← loadConfig "config.toml"
  let result ← run cfg brief "Explain Lean 4 types."
  discard (run cfg («export» "results/example.md") result)
