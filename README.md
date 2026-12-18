# Commander4 for Lean 4

Commander4 is a typed library over `codex exec`. Build a `Command α` locally, then use `run` to get an `Output α`. The [notebook](Commander4.ipynb) walks through the commands and two structured-output workflows.

```lean
import Commander4

open Commander4

def main : IO Unit := do
  let cfg ← loadConfig "config.toml"
  let decision ← run cfg answer "Is 2 + 2 equal to 4?"
  IO.println (repr decision.value)
  let brief := call <+> trim 100 <+> format "markdown"
  let reply ← run cfg brief "Explain the design tradeoffs."
  discard (run cfg («export» "results/brief.md") reply)
```

## Setup

Install [Elan](https://github.com/leanprover/elan) and run these commands from the repository root. The project pins Lean 4.36.0 and uses Lean and Lake libraries bundled with the toolchain.

```sh
lake build
lake test
```

Tests use Python 3 for local Codex process doubles. All assertions run in Lean. The test driver also checks the examples and notebook adapter. The original `python3 scripts/test.py` entry point runs the same suite.

For live examples, install and sign in to the Codex CLI, then check that the model in [config.toml](config.toml) is available to you. These commands make real model calls.

```sh
lake env lean --run examples/Example.lean
lake env lean --run examples/TypedOutputs.lean
```

## Commands

Use `run cfg command input`. Inputs can be strings, results, or earlier outputs. Read `output.value` for typed data, `text output` for the stored representation, `origin output` for provenance, and `resultMarkdown output` for display.

| Command | Payload | Behavior |
|---|---|---|
| `call` | `Reply` | Send the prompt directly |
| `answer` | `Option Bool` | Return yes, no, or unknown |
| `trim k` | `Shortened` | Shorten to at most k words |
| `format "markdown"` | `Formatted` | Change presentation |
| `rubric n` | `Rubric` | Generate n distinct criteria |
| `judge rub` | `Assessment` | Preserve the rubric and score each row |
| `cherrypicker context` | `Selection` | Verify exact excerpts and coordinates |
| `jeffAs Project` | `Project` | Derive a schema and decode the record |
| `jeff spec` | `Lean.Json` | Apply a schema supplied as text or an earlier output |
| `jsonify` | `Lean.Json` | Structure information as JSON |
| `load path` | `LoadedFile` | Read UTF-8 locally with `""` as input |
| `«export» path` | `FileWrite` | Save locally by extension, defaulting to HTML |
| `exportAs .plain path` | `FileWrite` | Save in an explicit format |
| `update path` | `FileWrite` | Replace an existing file |
| `Commander4.append path` | `FileWrite` | Append generated text with a separating newline |
| `act` | `ActionReport` | Request tool use and a report |
| `make` | `ProgramReport` | Create and test a program, defaulting to Lean |
| `resume chat` | `Reply` | Continue a conversation |
| `yolo command` | Same as command | Explicitly bypass the Codex sandbox and approvals |

Lean reserves `export`, so write `«export»` or use `exportAs`. Action and program checks are model reports. Review the evidence before relying on them.

## Composition and sessions

```lean
def compareStorage (cfg : Config) : IO Unit := do
  let chat ← session
  let shortChat := resume chat <+> trim 100 <+> instruction "Be direct."
  discard (run cfg shortChat "Remember that we are building a reading tracker.")
  discard (run cfg shortChat "Compare storage options for it.")
```

- `<+>` combines instructions into one initial call. It keeps the left payload type and validates every component. Conflicting schemas and sessions fail before execution.
- `inSession chat command` shares a conversation without changing the result type. `sessionId chat` returns the Codex thread ID once available.
- `trim` makes up to three retries in the same conversation. It keeps complete replies and reports exhaustion with the last response and history.
- `joinText a b` joins two inputs with a newline and keeps both histories. `decorate f result` transforms text while retaining provenance.
- `cherrypicker` only selects supplied text. For website research, fetch the page first, then use `inSession chat (cherrypicker page)`. Coordinates are inclusive, one-based rows and whitespace-separated words.
- Local reads and exports run separately. Model-driven edits check all validators and recheck the file against its snapshot before replacing it. Receipts count UTF-8 bytes.

## Typed JSON

```lean
structure Action where
  label : String
  isDemo : Bool
  deriving Lean.FromJson, ToJSONSchema

structure WebsiteBrief where
  primaryAction : Option Action
  actions : List Action
  deriving Lean.FromJson, ToJSONSchema

def extract (cfg : Config) (input : String) : IO WebsiteBrief := do
  let spec ← IO.ofExcept (schemaFor WebsiteBrief)
  IO.println spec.pretty
  let result ← run cfg (jeffAs WebsiteBrief) input
  return result.value
```

Derivation supports ordinary finite records, `String`, `Bool`, `Int`, `Nat`, `Lean.JsonNumber`, `Option`, `List`, and `Array`. Every field is required. A missing value for an optional field is represented by JSON `null`. The root must be an object. Derived schemas have a 64-level traversal limit. For custom encodings, provide matching `ToJSONSchema` and `Lean.FromJson` instances.

`schemaFromExample` infers a schema from a `Lean.ToJson` value. It rejects ambiguous samples such as empty arrays and nulls. It cannot infer integer restrictions or unseen alternatives. For additional domain checks use `decodeOutput decoder output`, which retains the original history.

`jeff` validates the schema before execution and checks the final response locally, including after a trim retry. Errors include paths such as `#/users/0/name`. The draft 2020-12 subset supports type unions, objects, arrays, tuples, bounds, enums, constants, uniqueness, contains counts, dependencies, conditionals, combinations and local JSON Pointers through object keys. Reference evaluation is limited to 256 hops. Unknown keywords, regex, formats, remote and dynamic references, and constraints alongside `$ref` are rejected. Use `allOf` for additional constraints.

## Scoring and numbers

Row scores multiply importance (0.3, 0.5, 0.8, 1), confidence (0.33, 0.66, 0.99) and verdict (1 for true, 0 for false, 0.5 for unknown). `totalScore` averages all rows and rounds once to 12 places, ties to even. `rescore saved` recalculates locally.

`Lean.JsonNumber` stores decimal values without floating-point conversion. Use `compare` for numeric equality across decimal scales. Spelling can change when re-encoding. The Lean parser rejects duplicate keys and positive exponents above 100,000. Keep IDs as strings to preserve leading zeros.

## Settings and history

Settings apply in order from TOML defaults to command options to explicit overrides. Use `configure {model := some "your-model"} cfg` to override settings and `quiet cfg` to suppress automatic printing. Reload configuration after editing prompts.

`prompt`, `schema`, `validate`, and `info` work locally. `runChecked` returns an `Except CommanderError (Output α)` in IO. `run` raises an IO error on failure. Session history survives response validation errors.

Use `history result`, `saveOrigin path result` and `loadOrigin path` to inspect or restore saved work. The Lean branch stores versioned JSON. Haskell `.origin` files use a different encoding. Saved histories may include prompts, responses, file contents and CLI arguments. Keep them private.

## Jupyter

```sh
python3 -m pip install jupyterlab ipykernel
python3 scripts/install_kernel.py
python3 -m jupyterlab Commander4.ipynb
```

The installer adds the kernel and Lean 4 syntax highlighting for JupyterLab 4 to your user account. If you already have the kernel, run `python3 scripts/install_highlighting.py` and reload JupyterLab. On Windows, use `python` in place of `python3`.

Select **Commander4 (Lean 4)** and run in order. The kernel runs Lean in this checkout. It keeps declarations, typed outputs and session handles between cells. Restart to clear state before redefining structures. Edit [notebook.toml](notebook.toml) and rerun the relevant cell to change an input. Rebuild with `lake build Commander4Notebook` and restart the kernel after library changes. Reinstall the kernel if the checkout moves.

### Writing a cell

Type `<-` as two characters. In a `let` binding, it runs an action and gives the result a name. Use `:=` to name a value. For example, this cell reads the saved rubric and displays the website scores and total.

```lean
let criteria <- rub.get
assessment.review (judge criteria)
```

The kernel wraps action cells in `#eval do`. Names introduced with `let` are local to the cell. Use `.save` and `.get` to share results. Standard Lean commands such as `def`, `structure`, `#check` and `#eval` still work. After upgrading, restart the kernel and run setup again.

### Reading JSON

In JupyterLab, a cell that prints a JSON object or array gets a searchable tree. Expand a field with its arrow or use **Find** to locate nested keys and values. Open **Formatted JSON** below the tree to select and copy the indented source. When the browser would round a number, the viewer shows the original text instead. The stored output stays unchanged.

The same viewer recognizes printed Lean records made of nested records, lists, strings, numbers, booleans and optional values. The tree displays the value of `some x` and represents `none` as `null`. Open **Original Lean record** to see the exact `repr` text. Later lines printed by the cell appear separately underneath. For types with custom representations, print `(Lean.toJson value).pretty` to use their JSON encoding.

### Website research

Codex uses live web search. To let Codex also open rendered pages, install Chrome and Node.js 20 or newer and run this once from the checkout.

```sh
npm ci --prefix support/browser --ignore-scripts
```

For research, rubric and scoring calls, Codex can then use Playwright MCP with an isolated Chrome profile. Only navigation and page snapshots are available through this browser. Navigation is preapproved for those calls and Playwright filters requests to the configured HTTPS origin. Use a trusted public domain in `notebook.toml`. These settings leave global Codex preferences unchanged.

Without this optional package Codex can still use its built-in web tools. Search may miss a site that opens in a browser. Check the sources before scoring. Rerunning research clears the previous website results and starts a fresh conversation.

## Layout

The library follows the [spec4 Lean flow](https://github.com/aleski-green/spec4/tree/15d881cbd15b04f702ccc421a2838f5ce5c85210/flow). [Specification](modules/Commander4/Commander4.spec.lean), [contract](modules/Commander4/Commander4.contract.lean) and [executable tests](modules/Commander4/Commander4.test.lean) share domain types. [Commander4.lean](Commander4.lean) imports the implementation in [Commander4/](Commander4/).
