import Commander4.Config
import Commander4.Schema
import Std.Sync.Mutex
import Std.Time

open Lean System
namespace Commander4

/-
<?why>keep codex process details outside command definitions
<?what>session handles argument handling and terminal transport
<?how>drain both streams and read the final message from a temporary file
-/

/- Pure code -/

abbrev RunM := ExceptT CommanderError IO

structure Session where private mk ::
  identity : ByteArray
  lock : Std.Mutex Unit
  state : IO.Ref (Option Turn)

structure Invocation where
  executable : String
  directory : Path
  env : Array (String × Option String)

structure Flag where
  key : String
  value : Option String

/-<proposition>name the explicit approval bypass option-/
def bypassFlag := "--dangerously-bypass-approvals-and-sandbox"

/-<proposition>normalize equivalent flag spellings-/
private def canonicalFlag (key : String) : String :=
  match key with
  | "-m" => "--model" | "-s" => "--sandbox" | "-C" => "--cd"
  | "-c" => "--config" | "-p" => "--profile" | "--yolo" => bypassFlag
  | other => other

/-<proposition>identify flags requiring an argument-/
private def valued := ["--model","--sandbox","--cd","--profile","--config","--output-schema",
  "--local-provider","--image","-i","--add-dir","--enable","--disable","--env","--remote",
  "--remote-auth-token-env","--thread-source","--cyber-access-program"]

/-<proposition>reserve output transport flags for the runner-/
private def managed := ["--json","--experimental-json","--output-last-message","-o",
  "--help","-h","--version","-V","--color","--","-"]

/-<proposition>reject missing values and reserved flags-/
private def parseFlags : Arguments → Checked (List Flag)
  | [] => pure []
  | arg :: rest => do
    let raw := (arg.takeWhile (· != '=')).toString
    let key := canonicalFlag raw
    ensure (!managed.contains key) s!"Commander4 manages {key}"
    if raw != arg then
      return ⟨key,some (arg.drop (raw.length+1)).toString⟩ :: (← parseFlags rest)
    if valued.contains key then
      let value :: tail := rest | throw s!"Missing value for {key}"
      return ⟨key,some value⟩ :: (← parseFlags tail)
    return ⟨key,none⟩ :: (← parseFlags rest)

/-<proposition>distinguish separate configuration keys-/
private def Flag.identity (flag : Flag) :=
  if flag.key == "--config" then flag.key ++ ((flag.value.getD "").takeWhile (· != '=')).toString
  else flag.key

/-<!security-check>keep sandbox settings unless bypass is explicitly selected-/
def flagsFor (opts : Options) (bypassRequested resuming : Bool) : Checked (List Flag) := do
  let flags ← parseFlags (optionsArgs opts)
  let flagRequestsBypass := flags.any fun flag => flag.key == bypassFlag && flag.value != some "false"
  let bypass := bypassRequested || opts.yolo.getD flagRequestsBypass
  let conflicts := ["--sandbox","--full-auto","--approve-for-me","--not-so-yolo"]
  let repeated := ["--image","-i","--add-dir","--enable","--disable"]
  let initialOnly := ["--image","-i","--worktree","--trust"]
  let mut kept : List Flag := []
  for flag in flags.reverse do
    if flag.key == bypassFlag || (bypass && conflicts.contains flag.key) then continue
    if resuming && initialOnly.contains flag.key then continue
    if !repeated.contains flag.key && kept.any (fun later => later.identity == flag.identity) then continue
    kept := flag :: kept
  if bypass then kept := kept ++ [⟨bypassFlag,none⟩]
  return kept

/-<!security-check>reject mismatched session identities-/
def readEvents (stdout : String) (requested : Option SessionId) : Checked (Option SessionId × String) := do
  let mut sid := requested
  let mut diagnostics := ""
  for line in stdout.splitOn "\n" do
    let .ok event := parseJSON line | continue
    let kind := field? event "type"
    if kind == some (.str "thread.started") then
      let some (.str id) := field? event "thread_id" | continue
      unless !id.isEmpty && id.toList.all (fun c => c.isAlphanum || c == '-') do
        throw "Invalid session ID"
      ensure (sid.isNone || sid == some id) "Codex reported conflicting session IDs"
      sid := some id
    if kind == some (.str "error") || kind == some (.str "turn.failed") then
      diagnostics := ((diagnostics ++ line ++ "\n").take 65536).toString
  return (sid, diagnostics)

/-<proposition>preserve the error category when lifting pure checks-/
def fromCheck (result : Checked α) (failure := CommanderError.configurationError) : RunM α :=
  match result with
  | .ok value => pure value
  | .error message => throw (failure message)

/- IO -/

/-<proposition>create an independent handle without contacting codex-/
def session : IO Session := do
  return ⟨← IO.getRandomBytes 16, ← Std.Mutex.new (), ← IO.mkRef none⟩

/-<proposition>read the most recently reported thread identifier-/
def sessionId (chat : Session) : IO (Option SessionId) := do
  return (← chat.state.get).bind Turn.sessionId

/-<proposition>resolve caller paths before changing directories-/
def absolute (path : Path) : IO Path := do
  let file := FilePath.mk path
  if file.isAbsolute then return path
  return ((← IO.Process.getCurrentDir) / file).toString

/-<proposition>timestamp a result and link its parent history-/
def record (operation input output : String) (parents : Origins)
    (args : Arguments := []) (cwd : Option Path := none) : IO Result := do
  let timestamp := (← Std.Time.Timestamp.now).toMillisecondsSinceUnixEpoch
  return ⟨output,[⟨operation,input,output,args,cwd,some timestamp.val.toNat,parents⟩]⟩

/-<proposition>write a new sibling before replacing the destination-/
def atomicWrite (path contents : String) : IO Unit := do
  let target := FilePath.mk path
  if let some parent := target.parent then IO.FS.createDirAll parent
  let nonce := (← IO.getRandomBytes 16).data.toList.map toString
  let temp := FilePath.mk (path ++ "." ++ String.intercalate "-" nonce ++ ".tmp")
  let handle ← IO.FS.Handle.mk temp .writeNew
  try
    handle.write contents.toUTF8
    handle.flush
    IO.FS.rename temp target
  finally
    if ← temp.pathExists then IO.FS.removeFile temp

/-<proposition>drain both streams concurrently while sending the prompt-/
private def communicate (inv : Invocation) (args : Arguments) (message : String) : IO IO.Process.Output := do
  let process ← IO.Process.spawn {
    cmd := inv.executable, args := args.toArray, cwd := some inv.directory, env := inv.env
    stdin := .piped, stdout := .piped, stderr := .piped
  }
  let (input,child) ← process.takeStdin
  let stdout ← IO.asTask child.stdout.readToEnd .dedicated
  let stderr ← IO.asTask child.stderr.readToEnd .dedicated
  try
    input.write message.toUTF8
    input.flush
  catch err =>
    if (← child.tryWait).isNone then
      child.kill
      throw err
  let exitCode ← child.wait
  return { exitCode, stdout := ← IO.ofExcept stdout.get, stderr := ← IO.ofExcept stderr.get }

/-<proposition>accept only a successful process with a final message-/
def execute (opts : Options) (flags : List Flag) (requested : Option SessionId)
    (cwd : Path) (name message : String) (parents : Origins) : RunM Turn := do
  let program := opts.executable.getD "codex"
  let bin ← if program.contains "/" || program.contains "\\" then absolute program else pure program
  let mut args := ["exec"]
  for flag in flags do
    let mut value := flag.value
    if ["--cd","--output-schema","--add-dir"].contains flag.key then
      value := some (← absolute (value.getD ""))
    args := args ++ [flag.key] ++ value.toList
  let tail := (requested.toList.flatMap fun sid => ["resume",sid]) ++ ["-"]
  args := args ++ ["--color","never","--json","--output-last-message"]
  let recorded := args ++ ["<temporary>"] ++ tail
  let inv : Invocation := ⟨bin, cwd, opts.env⟩
  IO.FS.withTempDir fun dir => do
    let finalPath := dir / "last.txt"
    let argv := opts.executableArgs ++ args ++ [finalPath.toString] ++ tail
    let output ← communicate inv argv message
    let (sid,diagnostics) ← fromCheck (readEvents output.stdout requested) .invalidResult
    if output.exitCode != 0 then throw (.executionError output.exitCode (output.stderr ++ diagnostics))
    unless ← finalPath.pathExists do throw (.invalidResult "Missing final message")
    let final ← IO.FS.readFile finalPath
    if final.isEmpty then throw (.invalidResult "Missing final message")
    let metadata := sid.toList.map fun id => Origin.mk "codex-session" "" id [] (some cwd) none []
    let result ← record name message final (metadata ++ parents) recorded (some cwd)
    return ⟨sid,result,cwd⟩

end Commander4
