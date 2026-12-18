import «Commander4.contract»
import Commander4Notebook
import TestEnv

open Commander4 TestEnv Lean

/-
<?why>check the library without sending prompts to a model
<?what>command schema file and session scenarios
<?how>run public functions against fixtures and local terminal doubles
-/

/- Pure code -/

structure Link where
  title : String
  enabled : Bool
  deriving FromJson, ToJson, ToJSONSchema, BEq

structure Brief where
  primary : Option Link
  links : List Link
  count : Int
  amount : JsonNumber
  deriving FromJson, ToJson, ToJSONSchema, BEq

structure Positive where
  positive : Int
  deriving ToJSONSchema

instance : FromJson Positive where
  fromJson? raw := do
    let n ← raw.getObjValAs? Int "positive"
    ensure (n > 0) "Must be positive"
    return ⟨n⟩

structure Scoped where
  label : String

instance : ToJSONSchema Scoped where
  spec := Json.mkObj [
    ("type", .str "object"),
    ("properties", Json.mkObj (["string","boolean"].map fun kind =>
      (kind,Json.mkObj [("$defs", Json.mkObj [("Item", typeSchema kind)]),("$ref",.str "#/$defs/Item")]))),
    ("default",Json.mkObj [("$ref", .str "literal data")])]

structure Recursive where
  label : String

instance : ToJSONSchema Recursive where
  spec := objectSchema [("next", Json.mkObj [("$ref",.str "#")])]

/-<falls>reject invalid constructors record updates and command results during elaboration-/
example : True := by
  fail_if_success have := (fun (cfg : Config) => info cfg "critic")
  fail_if_success have := (⟨"x",⟨1,by decide⟩⟩ : Shortened)
  fail_if_success have := (fun (x : Assessment) => {x with judgments := []})
  fail_if_success have := (fun (x : Output Bool) => {x with value := false})
  fail_if_success have := (fun (x : Formatted) => {x with formatName := ""})
  fail_if_success have := (fun (x : Shortened) => {x with wordLimit := ⟨1,by decide⟩})
  fail_if_success have := (fun (x : Criterion) => {x with question := ""})
  fail_if_success have := (fun (x : Selection) => {x with excerpts := []})
  fail_if_success have := (answer : Command Rubric)
  fail_if_success have := (jeffAs Brief : Command Bool)
  trivial

/-<edge>compare exact averages including halfway cases-/
def rowJson (n : Nat) (imp conf : String) (verdict : Option Bool) :=
  Json.mkObj [("criteria",.str s!"Row {n}"),("question",.str "Met?"),("importance",.str imp),
    ("confidence",.str conf),("answer",toJson verdict)]

/- IO -/

/-<edge>recalculate a saved judgment without model access-/
def savedScore (rows : List Json) : IO JsonNumber := do
  let raw := (Json.mkObj [("criteria",toJson rows)]).compress
  let result ← IO.ofExcept (rescore raw)
  return totalScore result.value

/-<edge>check schema responses and preflight failures from the original cases-/
def schemaCases (suite : Suite) : IO Unit := do
  let table ← readToml "fixtures/Commander4/schema.toml"
  for row in ← cases table "cases" do
    let id ← field row "id"
    let spec ← field row "schema"
    let raw ← field row "input"
    let some (.boolean _ expected) := row.find? `accept | throw (IO.userError "Missing expected result")
    let result := validate (jeff spec) raw
    check suite id (result.isOk == expected)
    if id == "nested violation" then
      match result with
      | .error message => check suite "nested error path" (message.contains "#/users/0/name")
      | _ => check suite "nested error path" false
  for row in ← cases table "invalid" do
    let spec ← field row "schema"
    check suite spec (!(schema (jeff spec)).isOk)
  for raw in ["NaN","Infinity","-Infinity","true false",r#"{"a":{"b":1,"b":2}}"#] do
    check suite raw (!(parseJSON raw).isOk)
  for raw in ["900021124124121213","-900021124124121213","0.12345678901234567890123456789",
      "1e4000","1e-4000",r#"{"id":"009001","label":"héllo 🌍"}"#] do
    let j ← IO.ofExcept (parseJSON raw)
    check suite raw (Schema.equal j (← IO.ofExcept (parseJSON j.compress)))
  for raw in ["42",r#"{"x":[]}"#,r#"{"x":null}"#,r#"{"x":[true,1]}"#,r#"{"x":[{"a":1},{"b":1}]}"#] do
    check suite ("reject ambiguous " ++ raw) (!(parseJSON raw >>= schemaFromExample).isOk)
  let inferred ← IO.ofExcept (parseJSON r#"{"nested":{"x":[1]}}"# >>= schemaFromExample)
  check suite "inferred empty array" (validate (jeff inferred.compress) r#"{"nested":{"x":[]}}"#).isOk
  check suite "inferred wrong element" (!(validate (jeff inferred.compress) r#"{"nested":{"x":[true]}}"#).isOk)
  for raw in [r#"{"links":[],"count":1,"amount":1}"#,r#"{"primary":null,"links":[],"count":1.5,"amount":1}"#,
      r#"{"primary":null,"links":[false],"count":1,"amount":1}"#,
      r#"{"primary":{"title":"Demo","enabled":1},"links":[],"count":1,"amount":1}"#,
      r#"{"primary":null,"links":[],"count":1,"amount":1,"extra":1}"#] do
    check suite raw (!(validate (jeffAs Brief) raw).isOk)
  let scopedSpec ← IO.ofExcept (schemaFor Scoped)
  check suite "names stay scoped" (validate (jeff scopedSpec.compress) r#"{"string":"x","boolean":true}"#).isOk
  check suite "distinct definitions" (!(validate (jeff scopedSpec.compress) r#"{"string":true,"boolean":true}"#).isOk)
  check suite "literal annotation" (scopedSpec.compress.contains "literal data")
  check suite "recursive derivation" (!(schemaFor Recursive).isOk)
  check suite "fractional coordinates" (!(validate (cherrypicker "hello")
    r#"{"excerpts":[{"start":{"row":1.00000000000000001,"word":1},"end":{"row":1,"word":1},"text":"hello"}]}"#).isOk)
  check suite "cross line selection" (validate (cherrypicker "a   b\n\nc d")
    r#"{"excerpts":[{"start":{"row":1,"word":2},"end":{"row":3,"word":1},"text":"b\n\nc"}]}"#).isOk
  check suite "scalar schema" (!(schemaFor String).isOk)
  check suite "domain decoder" (!(validate (call <+> jeffAs Positive) r#"{"positive":0}"#).isOk)
  check suite "cannot forge receipt" (!(validate («export» "missing") "fake").isOk)

/-<edge>retain all score combinations and round the average once to even-/
def scores (suite : Suite) : IO Unit := do
  for (imp,iw) in [("low",30),("med",50),("high",80),("crucial",100)] do
    for (conf,cw) in [("low",33),("med",66),("high",99)] do
      for (answer,aw) in [(some true,2),(none,1),(some false,0)] do
        let actual ← savedScore [rowJson 1 imp conf answer]
        let expected : JsonNumber := ⟨iw*cw*aw*5,5⟩
        check suite "exact row score" (compare actual expected == .eq)
  for (size,imp,expected) in [(7,"low","0.014142857143"),(1024,"low","0.000096679688"),(1024,"med","0.000161132812")] do
    let rows := (List.range size).map fun i => rowJson i imp "low" (some (i == 0))
    let total ← savedScore rows
    check suite "rounded total" (toString total == expected)
    check suite "row order" (total == (← savedScore rows.reverse))

/-<user>use a fresh directory and explicit child environment for each suite-/
def mock (cfg : Config) (root mode : String) (sessionFake := false) (response := "{}") : IO Config := do
  let script ← absolute (if sessionFake then "tests/fake_session.py" else "tests/fake_codex.py")
  let python := if System.Platform.isWindows then "python" else "python3"
  let env := #[("SIMPLE_TEST_DIR",some root),("SIMPLE_MODE",some mode),("PYTHONUTF8",some "1"),
    ("SCHEMA_RESPONSE",some response),("EDIT_PATH",some (root ++ "/protected.txt"))]
  return quiet (configure {executable := some python, executableArgs := [script], env} cfg)

/-<falls>reject bad settings and preserve literal placeholders-/
def settingsCases (suite : Suite) (root : String) : IO Unit := do
  let path := root ++ "/config.toml"
  for body in ["[defaults]\nmodel='a'\nmodel='b'","[defaults]\nmodle='x'","[commands.critic]\nprompt='x'",
      "[defaults]\nstream='yes'","[defaults]\nargs=['ok',4]"] do
    IO.FS.writeFile path body
    check suite body (!(← (loadConfig path).toBaseIO).isOk)
  IO.FS.writeFile path "[commands.trim]\nprompt=\"\"\"Shorten λ to {{words}} words.\\n{{input}}\"\"\"\n"
  let cfg ← loadConfig path
  let cli : Config := {
    global := {extraArgs := ["-m","from-default","-c","one=1"]}
    commands := Std.HashMap.ofList [("call",{options := {model := some "command", extraArgs := ["-c","two=2"]}})]
    overrides := {model := some "explicit", extraArgs := ["-c","one=updated"]}
  }
  let flags ← IO.ofExcept (flagsFor (cli.resolve ["call"]) false false)
  check suite "layer precedence" (flags.filterMap Flag.value == ["two=2","explicit","one=updated"])
  check suite "negative word limit" (!(mkWordLimit (-1)).isOk)
  check suite "zero count" (!(mkCount 0).isOk)
  for arg in ["-o","--color","--json","--output-last-message","--help","--","-","--model"] do
    check suite ("reserved or incomplete " ++ arg) (!(flagsFor {extraArgs := [arg]} false false).isOk)
  let guarded ← IO.ofExcept (flagsFor {extraArgs := ["--yolo=false","-s","read-only"]} false false)
  check suite "disabled bypass" (guarded.map Flag.key == ["--sandbox"])
  check suite "unicode template" ((prompt cfg (trim 3) "{{input}}").toOption == some "Shorten λ to 3 words.\n{{input}}")

/-<user>validate every component and retain the left payload in a single call-/
def commandCases (suite : Suite) (cfg : Config) (root : String) : IO Unit := do
  let fixture := fun mode => mock cfg root mode
  for (mode,expected) in [("answer-true",some true),("answer-false",some false),("answer-maybe",none)] do
    let decision ← run (← fixture mode) (answer <+> trim 10) "yes?"
    check suite mode (decision.value == expected && !decision.result.origin.isEmpty)
  let normal ← fixture "normal"
  let calls := fun (_ : Unit) => do return (← IO.FS.readFile (root ++ "/calls.jsonl")).length
  let before ← calls ()
  for cmd in [call <+> trim 0, call <+> rubric 0, call <+> answer <+> rubric 2,
      call <+> jeff "null", call <+> load "bad", call <+> format " "] do
    check suite "invalid command" (!(← runChecked normal cmd "bad").isOk)
  check suite "no subprocess before preflight" (before == (← calls ()))
  for mode in ["invalid-json","bad-answer"] do
    check suite mode (!(← runChecked (← fixture mode) (call <+> answer) "bad").isOk)
  let preserved ← run (← fixture "answer-true") (call <+> answer) "yes?"
  check suite "left payload retained" (preserved.value.replyText == text preserved)
  let countCalls := fun (_ : Unit) => do
    let logs ← IO.FS.readFile (root ++ "/calls.jsonl")
    return (logs.splitOn "\n").length
  let start ← countCalls ()
  let rub ← run (← fixture "rubric") (rubric 2 <+> format "markdown") "task"
  check suite "one initial request" ((← countCalls ()) == start+1)
  check suite "rubric" (rub.value.criteria.length == 2 && (resultMarkdown rub).contains "| criteria |")
  let review ← run (← fixture "judge") (judge rub <+> trim 100) "evidence"
  check suite "judge" (toString (totalScore review.value) == "0.53625" && (text review).contains "0.0825")
  check suite "judge display" ((resultMarkdown review).contains "| answer | confidence | score |")
  check suite "wrong rows" (!(← runChecked (← fixture "bad-judge") (judge rub) "bad").isOk)
  check suite "wrong count" (!(← runChecked (← fixture "bad-rubric") (rubric 2) "bad").isOk)
  let pick := cherrypicker "Start here\nFinish  books\n"
  let selection ← run (← fixture "selection") (pick <+> format "markdown") "books"
  check suite "spacing" (selection.value.excerpts.map Excerpt.excerptText == ["Finish  books"])
  for mode in ["bad-selection","bad-coordinates"] do
    check suite mode (!(← runChecked (← fixture mode) pick "bad").isOk)
  let action ← run (← fixture "act") act "list"
  check suite "action" (action.value.status == .done && (resultMarkdown action).contains "| Check |")
  check suite "bad report" (!(← runChecked (← fixture "bad-report") act "bad").isOk)
  let program ← run (← fixture "make") make "create"
  check suite "program" (program.value.status == .partialSuccess && (resultMarkdown program).contains "Hello.lean (lean4)")
  let generated ← run (← fixture "json") jsonify "parse"
  let decoded ← IO.ofExcept (decodeOutput (fun j => j.getObjValAs? String "name") generated)
  check suite "decode" (decoded.value == "Reading Tracker" && origin decoded == origin generated)
  let joined := joinText "a" "b"
  check suite "join" (text joined == "a\nb")
  let description := info cfg (jeffAs Brief)
  check suite "inspection" ((text description).contains "Output Brief" && (text description).contains "def validate")
  let large ← run (← fixture "large-transport") call (String.ofList (List.replicate 300000 'x'))
  check suite "large transport" (text large == "A complete reply.")
  let failure ← runChecked (← fixture "process-failure") call "fail"
  check suite "diagnostics" (match failure with
    | .error (.executionError 7 detail) => detail.contains "transport stderr" && detail.contains "transport event"
    | _ => false)
  for mode in ["conflicting-session","missing-final"] do
    check suite mode (!(← runChecked (← fixture mode) call "bad").isOk)
  let opts := {normal.overrides with sandbox := some "read-only"}
  let enabled ← run (configure opts normal) (yolo call) "fake only"
  let args := (origin enabled).flatMap Origin.arguments
  check suite "explicit bypass" (args.contains bypassFlag && !args.contains "--sandbox")

/-<user>reuse one conversation across retries and typed follow ups-/
def sessionCases (suite : Suite) (cfg : Config) (root : String) : IO Unit := do
  let chat ← session
  let direct := inSession chat (format "markdown" <+> trim 3)
  check suite "lazy" (← sessionId chat).isNone
  let start ← IO.FS.readFile (root ++ "/calls.jsonl")
  let result ← run (← mock cfg root "trim" true) direct "Explain"
  let sid ← sessionId chat
  let after ← IO.FS.readFile (root ++ "/calls.jsonl")
  check suite "one retry only" ((after.splitOn "\n").length == (start.splitOn "\n").length+2)
  check suite "retry" (sid.isSome && text result == "Keep complete sentences.")
  let second ← run (← mock cfg root "normal") (resume chat <+> instruction "Be direct") "again"
  check suite "retained history" (sid == (← sessionId chat) && (text (history second)).contains "trim-retry")
  let other ← session
  let normal ← mock cfg root "normal"
  check suite "conflict" (!(← runChecked normal (resume chat <+> resume other) "?").isOk)
  let ephemeral := configure {normal.overrides with extraArgs := ["--ephemeral"]} normal
  check suite "ephemeral" (!(← runChecked ephemeral (resume other) "?").isOk)
  let failed ← runChecked (← mock cfg root "exhaust" true) (inSession other (trim 3)) "long"
  check suite "exhaustion" (match failed with | .error (.trimLimitExceeded _ 4 _) => true | _ => false)
  let kept ← sessionId other
  let _ ← run normal (resume other) "continue"
  check suite "recover" (kept.isSome && kept == (← sessionId other) && kept != sid)
  let page ← run (← mock cfg root "website-text" true) (resume chat) "fetch"
  let evidence ← run (← mock cfg root "website-pick" true) (inSession chat (cherrypicker page)) "pick"
  check suite "shared context" (evidence.value.excerpts.map Excerpt.excerptText == ["Automate team workflows."])
  check suite "web search" ((origin page).any fun node => node.arguments.contains "web_search=\"live\"")
  let typed ← session
  let link ← run (← mock cfg root "typed-trim") (inSession typed (jeffAs Link <+> trim 3)) "extract"
  check suite "typed retry" (link.value == ⟨"Demo",true⟩ && (text (history link)).contains "resume")
  let spec := r#"{"type":"object","required":["name"]}"#
  let bad ← runChecked (← mock cfg root "schema-trim") (jeff spec <+> trim 3) "extract"
  check suite "retry validation" (!bad.isOk)
  let absent : Brief := ⟨none,[],900021124124121213,0.123456789012345678901⟩
  let present : Brief := ⟨some link.value,[link.value],2,0.75⟩
  for expected in [absent,present] do
    let mockCfg ← mock cfg root "schema" false (toJson expected).compress
    let brief ← run mockCfg (inSession typed (jeffAs Brief <+> format "markdown")) "extract"
    check suite "typed record" (brief.value == expected)

/-<edge>keep the browser on one origin while Codex can still search the web-/
def websiteCases (suite : Suite) (cfg : Config) : IO Unit := do
  let site := "https://example.org"
  for suffix in ["", "/", "/about?q=1", "?x=2", "#pricing"] do
    check suite "page origin" ((Notebook.websiteOrigin (site ++ suffix)).toOption == some site)
  for url in ["file:///local", "http://example.org", "https://127.0.0.1/", "https://[::1]/",
      "https://user@example.org", "https://example.org;other.org", "https://*.example.org"] do
    check suite ("reject " ++ url) (!(Notebook.websiteOrigin url).isOk)
  let settings ← Notebook.researchConfig cfg site
  let args := (settings.resolve ["call"]).extraArgs
  check suite "native web search" (args.contains "web_search=\"live\"")
  let installed ← System.FilePath.pathExists "support/browser/node_modules/@playwright/mcp/cli.js"
  let browser := args.find? (·.startsWith "mcp_servers.research_browser=")
  check suite "optional browser" (installed == browser.isSome)
  if let some server := browser then
    check suite "isolated browser" (server.contains "--isolated" && server.contains ("\"--allowed-origins\",\"" ++ site ++ "\""))
    check suite "only read the page" (server.contains "enabled_tools=[\"browser_navigate\",\"browser_snapshot\"]")

/-<user>combine ordinary Lean commands with ASCII notebook actions-/
def notebookCases (suite : Suite) : IO Unit := do
  let cells := ["open Commander4 Notebook", "def exampleCount := 5",
    "let count <- pure exampleCount\nIO.println count", "let x := 2\nIO.println (x + 1)",
    "IO.println \"<-\"", "#eval 2 + 2", "IO.println missingName", "IO.println exampleCount"]
  let input := String.intercalate "\n" (cells.map fun code => (toJson code).compress)
  let result ← IO.Process.output {cmd := "lake", args := #["env","lean","--run","support/Kernel.lean"]} (some (input ++ "\n"))
  unless result.exitCode == 0 do throw (IO.userError result.stderr)
  let lines := result.stdout.trimAscii.toString.splitOn "\n"
  let expected := [some "", some "", some "5", some "3", some "<-", some "4", none, some "5"]
  check suite "one reply per cell" (lines.length == expected.length)
  for line in lines, wanted in expected do
    let reply ← IO.ofExcept (Json.parse line)
    let ok ← IO.ofExcept (reply.getObjValAs? Bool "ok")
    let output ← IO.ofExcept (reply.getObjValAs? String "output")
    let actual := if ok then some output.trimAscii.toString else none
    check suite "notebook result" (actual == wanted)

/-<falls>reject invalid and concurrent edits without overwriting user data-/
def fileCases (suite : Suite) (cfg : Config) (root : String) : IO Unit := do
  let path := root ++ "/protected.txt"
  let normal ← mock cfg root "normal"
  let saved ← run normal («export» path) "héllo"
  check suite "utf8 bytes" (saved.value.writtenBytes == 6)
  let loaded ← run normal (load path) ""
  check suite "local load" (text loaded == "héllo")
  let html ← run normal («export» (root ++ "/page")) loaded
  check suite "html" (html.value.writtenBytes == (← IO.FS.readBinFile (root ++ "/page.html")).size)
  let updated ← run normal (update path <+> trim 3) "replace"
  let appended ← run normal (Commander4.append path <+> trim 3) "add"
  check suite "edit receipts" (updated.value.writeMode == .replaced && appended.value.writtenBytes == 35)
  let savedPath := root ++ "/saved.origin"
  saveOrigin savedPath appended
  check suite "history" ((← loadOrigin savedPath) == toResult appended)
  let chat ← session
  let invalid ← mock cfg root "schema" false r#"{"positive":0}"#
  let bad ← runChecked invalid (inSession chat (jeffAs Positive <+> update path)) "edit"
  check suite "domain guard" (!bad.isOk && (← sessionId chat).isSome && (← IO.FS.readFile path) == text appended)
  let invalidEdit ← runChecked (← mock cfg root "bad-answer") (answer <+> update path) "bad"
  check suite "failed validation preserves file" (!invalidEdit.isOk && (← IO.FS.readFile path) == text appended)
  let changed ← runChecked (← mock cfg root "concurrent-edit") (update path) "change"
  check suite "concurrent guard" (!changed.isOk && (← IO.FS.readFile path) == "another writer")

/-<user>report all completed assertions and fail on missing prerequisites-/
def main : IO UInt32 := do
  let suite ← IO.mkRef ({} : Counts)
  try
    schemaCases suite
    scores suite
    notebookCases suite
    let cfg ← loadConfig "config.toml"
    websiteCases suite cfg
    IO.FS.withTempDir fun dir => do
      settingsCases suite dir.toString
      commandCases suite cfg dir.toString
      sessionCases suite cfg dir.toString
      fileCases suite cfg dir.toString
    report suite
  catch err =>
    IO.eprintln s!"Aborted after {(← suite.get).passed} passes, remaining checks unrun: {err}"
    return 1
