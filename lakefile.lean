import Lake

open Lake DSL

/-
<?why>build and verify the library from a clean checkout
<?what>lake targets for the library notebook and tests
<?how>compile the imports and run the lean assertions with mock processes
-/

/- Pure code -/

package commander4 where
  version := v!"0.1.0"

lean_lib Commander4Spec where
  srcDir := "modules/Commander4"
  roots := #[`«Commander4.spec», `«Commander4.contract»]

@[default_target]
lean_lib Commander4

lean_lib TestEnv where
  srcDir := "test-env"

lean_lib Commander4Notebook where
  srcDir := "support"

/- IO -/

@[test_driver]
script verify do
  let commands := [
    #["build","Commander4Notebook","TestEnv"],
    #["env","lean","examples/Example.lean"],
    #["env","lean","examples/TypedOutputs.lean"],
    #["env","lean","support/Kernel.lean"],
    #["env","lean","--run","modules/Commander4/Commander4.test.lean"]]
  for args in commands do
    let child ← IO.Process.spawn {cmd := "lake", args}
    let status ← child.wait
    if status != 0 then return status
  return 0
