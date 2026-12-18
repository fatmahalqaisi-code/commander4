import Commander4.Payloads
import Commander4.Transport

open Lean
namespace Commander4

/-
<?why>preserve raw values during display and export
<?what>prompt conversion history and markdown rendering
<?how>attach parent origins and format only the displayed copy
-/

/- Pure code -/

class Prompt (α : Type) where
  toResult : α → Result

export Prompt (toResult)

instance : Prompt String where
  toResult input := ⟨input,[⟨"input",input,input,[],none,none,[]⟩]⟩

instance : Prompt Result := ⟨id⟩

/-<proposition>read the stored representation-/
def text [Prompt α] (input : α) := (toResult input).text

/-<proposition>return the input history-/
def origin [Prompt α] (input : α) := (toResult input).origin

/-<proposition>record a transformation and its parents-/
def annotate (operation input output : String) (parents : Origins) : Result :=
  ⟨output,[⟨operation,input,output,[],none,parents.head?.bind Origin.createdAt,parents⟩]⟩

/-<proposition>preserve the input history when changing text-/
def decorate [Prompt α] (f : String → String) (input : α) :=
  annotate "decorate" (text input) (f (text input)) (origin input)

/-<proposition>join two inputs in order with both histories-/
def joinText [Prompt α] [Prompt β] (left : α) (right : β) :=
  annotate "joinText" "" (text left ++ "\n" ++ text right) (origin left ++ origin right)

/-<proposition>expose the complete provenance tree-/
def history [Prompt α] (input : α) : Result :=
  ⟨(toJson (origin input)).pretty, origin input⟩

/-<!security-check>prevent generated markup from executing in saved pages-/
private def escapeHtml (s : String) :=
  (((s.replace "&" "&amp;").replace "<" "&lt;").replace ">" "&gt;").replace "\"" "&quot;"

/-<proposition>highlight only known tokens after escaping their contents-/
private def highlight (line : String) : String := Id.run do
  let keywords := words "import namespace end def theorem lemma inductive structure instance deriving match with do let if then else fun return by where class true false null"
  let mut output := ""
  let mut token := ""
  let mut quoted := false
  let mut escaped := false
  let span := fun kind value => "<span class=\"" ++ kind ++ "\">" ++ escapeHtml value ++ "</span>"
  let render := fun word =>
    if keywords.contains word then span "keyword" word
    else if word.toNat?.isSome then span "number" word
    else escapeHtml word
  if ["--","//","# "].any (fun marker => line.trimAsciiStart.startsWith marker) then
    return span "comment" line
  for c in line.toList do
    if quoted then
      token := token.push c
      if c == '"' && !escaped then
        output := output ++ span "string" token
        token := ""
        quoted := false
      escaped := c == '\\' && !escaped
    else if c.isAlphanum || c == '_' then token := token.push c
    else
      output := output ++ render token
      token := ""
      if c == '"' then
        quoted := true
        token := "\""
      else output := output ++ escapeHtml (String.singleton c)
  return output ++ render token

/-<proposition>separate fenced code from surrounding text-/
private def htmlBlocks (contents : String) : String := Id.run do
  let mut output := "<pre><code>"
  let mut fenced := false
  for line in contents.splitOn "\n" do
    if line.startsWith "```" then
      output := output ++ "</code></pre>"
      if !fenced then output := output ++ "<small>" ++ escapeHtml (line.drop 3).toString ++ "</small>"
      output := output ++ "<pre><code>"
      fenced := !fenced
    else output := output ++ highlight line ++ "\n"
  return output ++ "</code></pre>"

/-<proposition>wrap escaped text in a standalone document-/
def htmlDocument (title contents : String) : String :=
  let heading := escapeHtml title
  let style := "body{margin:3rem auto;max-width:60rem;background:#10151d;color:#e5eaf1;font:16px system-ui;padding:0 2rem}pre{white-space:pre-wrap;overflow-wrap:anywhere;background:#192230;line-height:1.7;padding:1.5rem;border-radius:12px}.keyword{color:#c6a0f6}.string{color:#a6da95}.number{color:#f5a97f}.comment,small{color:#91a1b5}"
  "<!doctype html><html lang=\"en\"><meta charset=\"utf-8\"><meta name=\"viewport\" content=\"width=device-width,initial-scale=1\"><title>" ++
    heading ++ "</title><style>" ++ style ++ "</style><main><h1>" ++ heading ++ "</h1><pre><code>" ++
    escapeHtml contents ++ "</code></pre></main></html>\n"

/-<proposition>keep table separators inside the current cell-/
private def cell (v : Json) : String :=
  match v with
  | .str s => (s.replace "|" "\\|").replace "\n" "<br>"
  | .null => "maybe"
  | other => other.compress

/-<proposition>render ordered rows with a header-/
private def table (headers : List String) (rows : List (List String)) : String :=
  let line := fun values => "| " ++ String.intercalate " | " values ++ " |\n"
  line headers ++ line (headers.map fun _ => "---") ++ String.join (rows.map line)

/-<proposition>show the reported checks and their evidence-/
private def reportMarkdown (j : Json) : Checked String := do
  let summary ← j.getObjValAs? String "summary"
  let status ← j.getObjValAs? String "status"
  let mut out := "**" ++ status ++ "** — " ++ summary ++ "\n"
  for key in ["artifacts","changes","run","checks","blockers"] do
    let rows := elements ((field? j key).getD .null)
    if rows.isEmpty then continue
    out := out ++ "\n**" ++ key.capitalize ++ "**\n\n"
    if key == "checks" then
      out := out ++ table ["Check","Outcome","Evidence"] (rows.map fun row =>
        ["name","outcome","evidence"].map fun k => cell ((field? row k).getD .null))
    else
      for row in rows do
        if key == "artifacts" then
          out := out ++ "- " ++ (← row.getObjValAs? String "path") ++ " (" ++ (← row.getObjValAs? String "language") ++ ")\n"
        else out := out ++ "- " ++ cell row ++ "\n"
  return out

/-<proposition>choose the display according to the original operation-/
private def renderData (op : String) (j : Json) : Checked String := do
  match op with
  | "answer-data" => return reprStr (← j.getObjValAs? (Option Bool) "answer")
  | "rubric-data" | "judge-data" =>
    let judged := op == "judge-data"
    let columns := ["criteria","question","importance"] ++ if judged then ["answer","confidence","score"] else []
    let rows ← j.getObjValAs? (List Json) "criteria"
    let grid := table columns (rows.map fun row => columns.map fun k => cell ((field? row k).getD .null))
    if judged then return grid ++ "\n**Total** " ++ cell (← j.getObjVal? "total")
    return grid
  | "cherrypicker-data" =>
    let rows ← j.getObjValAs? (List Json) "excerpts"
    let coord := fun (p : Position) => s!"{p.row}:{p.word}"
    let cells ← rows.mapM fun row => do
      return [coord (← row.getObjValAs? Position "start"), coord (← row.getObjValAs? Position "end"),
        cell (← row.getObjVal? "text")]
    return table ["start","end","text"] cells
  | "act-data" | "make-data" => reportMarkdown j
  | _ => throw "No renderer"

/-<proposition>keep the raw text when no special display applies-/
def resultMarkdown [Prompt α] (input : α) : String := Id.run do
  let raw := toResult input
  let some node := raw.origin.head? | return raw.text
  if ["export","append-file","update-file"].contains node.operation then
    return "Saved " ++ escapeHtml node.inputText
  if !node.operation.endsWith "-data" then return raw.text
  return ((parseJSON raw.text >>= renderData node.operation).toOption).getD raw.text

/- IO -/

/-<proposition>persist the result with a format version-/
def saveOrigin [Prompt α] (path : Path) (input : α) : IO Unit :=
  atomicWrite path (Json.mkObj [("version",toJson 1),("result",toJson (toResult input))]).compress

/-<proposition>reject unknown history formats-/
def loadOrigin (path : Path) : IO Result := do
  let saved ← IO.ofExcept (parseJSON (← IO.FS.readFile path))
  unless field? saved "version" == some (toJson 1) do throw (IO.userError "Unknown history version")
  IO.ofExcept (saved.getObjValAs? Result "result")

end Commander4
