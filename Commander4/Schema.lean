import «Commander4.contract»

open Lean
namespace Commander4

/-
<?why>reject malformed schemas and mismatched responses locally
<?what>json schema checks for the supported draft
<?how>walk object keys and array positions with exact decimal comparisons
-/

/- Pure code -/

/-<proposition>use the specified traversal and retry bounds-/
def limits : Limits := ⟨⟨3,rfl⟩,⟨256,rfl⟩,⟨64,rfl⟩⟩

abbrev Checked := Except String

abbrev parseJSON := Json.parse

abbrev encodeJSON := Json.compress

/-<proposition>return a diagnostic for an unmet condition-/
def ensure (ok : Bool) (msg : String) : Checked Unit :=
  unless ok do throw msg

/-<proposition>look up an optional object field-/
def field? (j : Json) (k : String) := (j.getObjVal? k).toOption

/-<proposition>enumerate object properties-/
def entries (j : Json) : List (String × Json) :=
  match j with | .obj o => o.toList | _ => []

/-<proposition>read ordered array members-/
def elements (j : Json) : List Json :=
  match j with | .arr a => a.toList | _ => []

/-<proposition>describe one json type-/
def typeSchema (s : String) := Json.mkObj [("type", .str s)]

/-<proposition>require all declared fields and no extras-/
def objectSchema (fields : List (String × Json)) := Json.mkObj [
  ("type", .str "object"), ("properties", Json.mkObj fields),
  ("required", toJson (fields.map Prod.fst)), ("additionalProperties", .bool false)]

/-<proposition>use one schema for every element-/
def arraySchema (item : Json) := Json.mkObj [("type", .str "array"), ("items", item)]

/-<proposition>allow only the named choices-/
def enumSchema (xs : List String) := Json.mkObj [("type", .str "string"), ("enum", toJson xs)]

namespace Schema

/-<proposition>escape object keys in diagnostic paths-/
private def child (path k : String) := path ++ "/" ++ ((k.replace "~" "~0").replace "/" "~1")

/-<proposition>resolve local pointers through object keys only-/
def resolve (root : Json) (ref : String) : Checked Json := do
  if ref == "#" then return root
  ensure (ref.startsWith "#/" && !ref.contains "%" &&
    !(((ref.replace "~0" "").replace "~1" "").contains "~")) s!"Unsupported reference {ref}"
  let mut current := root
  for piece in (ref.drop 2).toString.splitOn "/" do
    let some next := field? current ((piece.replace "~1" "/").replace "~0" "~")
      | throw s!"Unresolved reference {ref}"
    current := next
  return current

/-<proposition>compare nested values by numeric value and structure-/
partial def equal (a b : Json) : Bool :=
  match a, b with
  | .num x, .num y => compare x y == .eq
  | .arr xs, .arr ys => xs.size == ys.size && (xs.zip ys).all fun (x,y) => equal x y
  | .obj xs, .obj ys => xs.size == ys.size && xs.toList.all fun (k,v) =>
      (ys.get? k).any (equal v)
  | _, _ => a == b

/-<proposition>treat equivalent decimal spellings as duplicates-/
private def unique (xs : List Json) := (xs.eraseDupsBy equal).length == xs.length

/-<proposition>accept only mathematically integral values-/
def integer? (x : JsonNumber) : Option Int := do
  if x.mantissa == 0 then return 0
  guard (x.exponent < (toString x.mantissa.natAbs).length)
  let scale : Int := 10 ^ x.exponent
  guard (x.mantissa % scale == 0)
  return x.mantissa / scale

/-<proposition>limit counts to nonnegative signed machine integers-/
private def count? (j : Json) : Option Nat := do
  let n ← integer? (← j.getNum?.toOption)
  guard (0 ≤ n && n ≤ 9223372036854775807)
  return n.toNat

/-<proposition>require an array of distinct property names-/
private def names (v : Json) := v.getArr?.isOk && (elements v).all (·.getStr?.isOk) &&
  unique (elements v)

/-<proposition>identify maps of named schemas-/
private def maps := ["properties","$defs","definitions","dependentSchemas"]

/-<proposition>identify keywords containing one schema-/
private def single := ["items","additionalProperties","propertyNames","contains","not","if","then","else"]

/-<proposition>identify ordered arrays of schemas-/
private def many := ["allOf","anyOf","oneOf","prefixItems"]

/-<proposition>identify integral length and count constraints-/
private def counts := ["minLength","maxLength","minProperties","maxProperties","minItems",
  "maxItems","minContains","maxContains"]

/-<proposition>identify decimal constraints-/
private def bounds := ["minimum","maximum","exclusiveMinimum","exclusiveMaximum","multipleOf"]

/-<proposition>identify string annotations-/
private def strings := ["title","description","$comment"]

/-<proposition>identify boolean annotations-/
private def flags := ["deprecated","readOnly","writeOnly"]

/-<proposition>list permitted json types-/
private def types := ["object","array","number","integer","boolean","string","null"]

/-<proposition>reject unsupported keywords and malformed subschemas-/
private partial def checkNode (root node : Json) (path : String) (seen : List String) : Checked Unit := do
  if node.getBool?.isOk then return
  ensure node.getObj?.isOk s!"{path}: expected a schema object or boolean"
  for (k,v) in entries node do
    let p := child path k
    let check := fun b => ensure b s!"{p}: invalid or unsupported schema keyword/value"
    if (field? node "$ref").isSome then
      ensure ((["$ref","$defs","definitions","$schema","default","examples"] ++ strings ++ flags).contains k)
        s!"{p}: combine constraints with a reference using allOf"
    if maps.contains k then
      check v.getObj?.isOk
      for (name,s) in entries v do checkNode root s (child p name) seen
    else if single.contains k then checkNode root v p seen
    else if many.contains k then
      check (!(elements v).isEmpty)
      for s in elements v, i in [: (elements v).length] do checkNode root s (child p (toString i)) seen
    else if counts.contains k then check (count? v).isSome
    else if bounds.contains k then
      let n ← v.getNum?
      check (k != "multipleOf" || n.mantissa > 0)
    else if flags.contains k || k == "uniqueItems" then check v.getBool?.isOk
    else if strings.contains k then check v.getStr?.isOk
    else match k with
      | "$schema" => check (v == .str "https://json-schema.org/draft/2020-12/schema")
      | "$ref" =>
        let ref ← v.getStr?
        unless seen.contains ref do checkNode root (← resolve root ref) ref (ref :: seen)
      | "enum" => check (!(elements v).isEmpty && unique (elements v))
      | "type" =>
        let valid := fun (t : Json) => types.contains (t.getStr?.toOption.getD "")
        check (valid v || (names v && !(elements v).isEmpty && (elements v).all valid))
      | "required" => check (names v)
      | "dependentRequired" => check (v.getObj?.isOk && (entries v).all (names ·.2))
      | "examples" => check v.getArr?.isOk
      | "default" | "const" => pure ()
      | _ => check false

/-<proposition>check the entire schema before execution-/
def check (s : Json) := checkNode s s "#" ["#"]

/-<proposition>match a value against a declared type-/
private def hasType (v : Json) (t : Json) : Bool :=
  match v with
  | .null => t == .str "null"
  | .str _ => t == .str "string"
  | .bool _ => t == .str "boolean"
  | .obj _ => t == .str "object"
  | .arr _ => t == .str "array"
  | .num x => t == .str "number" || (t == .str "integer" && (integer? x).isSome)

/-<proposition>test divisibility without expanding large powers of ten-/
private def multiple (a b : JsonNumber) : Bool := Id.run do
  if a.mantissa == 0 then return true
  let mut m := a.mantissa.natAbs
  let d := b.mantissa.natAbs
  if a.exponent > b.exponent then
    let gap := a.exponent - b.exponent
    return gap < (toString m).length && m % (d * 10 ^ gap) == 0
  let mut e := b.exponent - a.exponent
  let mut x := 10
  while e > 0 do
    if e % 2 == 1 then m := m * x % d
    x := x * x % d
    e := e / 2
  return m % d == 0

/-<proposition>identify missing fields by instance path-/
private def required (path : String) (value keys : Json) : Checked Unit := do
  for key in elements keys do
    let name ← key.getStr?
    ensure (field? value name).isSome s!"{child path name}: missing required property"

/-<proposition>evaluate constraints with bounded reference traversal-/
private partial def visit (root s v : Json) (path : String) (fuel : Nat) : Checked Unit := do
  let assertAt := fun b (k : String) => ensure b s!"{path}: failed {k}"
  assertAt (s != .bool false) "false schema"
  let get := fun k => (field? s k).getD .null
  let sub := fun spec => visit root spec v path fuel
  let fits := fun spec => (sub spec).isOk
  if let some r := field? s "$ref" then
    assertAt (fuel != 0) "reference depth"
    visit root (← resolve root (← r.getStr?)) v path (fuel - 1)
  if let some t := field? s "type" then
    assertAt (hasType v t || (elements t).any (hasType v)) "type"
  if let some c := field? s "const" then assertAt (equal c v) "const"
  if let some e := field? s "enum" then assertAt ((elements e).any (equal v)) "enum"
  for spec in elements (get "allOf") do sub spec
  if let some a := field? s "anyOf" then assertAt ((elements a).any fits) "anyOf"
  if let some a := field? s "oneOf" then assertAt (((elements a).filter fits).length == 1) "oneOf"
  if let some a := field? s "not" then assertAt (!fits a) "not"
  if let some a := field? s "if" then sub (get (if fits a then "then" else "else"))
  let size := fun (label : String) (n lo : Nat) => do
    assertAt (n ≥ (count? (get ("min" ++ label))).getD lo) ("min" ++ label)
    assertAt (n ≤ (count? (get ("max" ++ label))).getD n) ("max" ++ label)
  match v with
  | .str t => size "Length" t.length 0
  | .obj o =>
    size "Properties" o.size 0
    required path v (get "required")
    for (k,x) in o.toList do
      let p := child path k
      visit root (get "propertyNames") (.str k) p fuel
      visit root ((field? (get "properties") k).getD (get "additionalProperties")) x p fuel
      if let some keys := field? (get "dependentRequired") k then required path v keys
      if let some dep := field? (get "dependentSchemas") k then sub dep
  | .arr xs =>
    size "Items" xs.size 0
    if get "uniqueItems" == .bool true then assertAt (unique xs.toList) "uniqueItems"
    let specs := (elements (get "prefixItems")).toArray
    for x in xs, i in [:xs.size] do
      visit root (specs[i]?.getD (get "items")) x (child path (toString i)) fuel
    if let some c := field? s "contains" then
      size "Contains" (xs.filter fun x => (visit root c x path fuel).isOk).size 1
  | .num n =>
    for k in bounds do
      if let .num b := get k then
        assertAt (match k with
          | "minimum" => !(n < b)
          | "maximum" => !(b < n)
          | "exclusiveMinimum" => b < n
          | "exclusiveMaximum" => n < b
          | _ => multiple n b) k
  | _ => pure ()

/-<proposition>start response validation at the document root-/
def validate (s v : Json) := visit s s v "#" limits.referenceHops.val

/-<proposition>reject ambiguous samples while inferring nested types-/
partial def inferShape (j : Json) : Checked Json := do
  match j with
  | .null => throw "Cannot infer a type from null"
  | .str _ => return typeSchema "string"
  | .bool _ => return typeSchema "boolean"
  | .num _ => return typeSchema "number"
  | .obj o => return objectSchema (← o.toList.mapM fun (k,v) => do pure (k, ← inferShape v))
  | .arr a =>
    let some first := a[0]? | throw "Cannot infer an empty array"
    let shape ← inferShape first
    for x in a do ensure (shape == (← inferShape x)) "Inconsistent array element types"
    return arraySchema shape

end Schema

/-<proposition>require an object example for schema inference-/
def schemaFromExample [ToJson α] (sample : α) : Checked Json := do
  let j := toJson sample
  ensure j.getObj?.isOk "Expected an object example"
  Schema.inferShape j

/- IO -/

end Commander4
