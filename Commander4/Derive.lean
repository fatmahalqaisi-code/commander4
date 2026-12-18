import Commander4.Schema
import Lean.Elab.Deriving.Basic

open Lean Elab Command
namespace Commander4

/-
<?why>describe records without sample values
<?what>schema instances for lean types
<?how>follow field projections and expand scoped definitions
-/

/- Pure code -/

class ToJSONSchema (α : Type) where
  spec : Json
  typeName : String := "record"

instance : ToJSONSchema String := ⟨typeSchema "string", "String"⟩

instance : ToJSONSchema Bool := ⟨typeSchema "boolean", "Bool"⟩

instance : ToJSONSchema Int := ⟨typeSchema "integer", "Int"⟩

instance : ToJSONSchema Nat := ⟨(typeSchema "integer").setObjVal! "minimum" (toJson 0), "Nat"⟩

instance : ToJSONSchema JsonNumber := ⟨typeSchema "number", "JsonNumber"⟩

instance [s : ToJSONSchema α] : ToJSONSchema (List α) := ⟨arraySchema s.spec, "List"⟩

instance [s : ToJSONSchema α] : ToJSONSchema (Array α) := ⟨arraySchema s.spec, "Array"⟩

instance [s : ToJSONSchema α] : ToJSONSchema (Option α) :=
  ⟨Json.mkObj [("anyOf", .arr #[s.spec, typeSchema "null"])], "Option"⟩

/-<proposition>infer the field schema from its projection type-/
def fieldSchema (_ : α → β) [s : ToJSONSchema β] := s.spec

/-<proposition>resolve references within the nearest definition scope-/
private partial def expand (scope node : Json) (depth : Nat) : Checked Json := do
  if depth > limits.derivedDepth.val then throw "Recursive or excessively deep derived schema"
  ensure (node.getObj?.isOk || node.getBool?.isOk) "Expected a schema object or boolean"
  let root := if (field? node "$defs").isSome || (field? node "definitions").isSome then node else scope
  if let some ref := field? node "$ref" then
    let annotations := ["$ref","$defs","definitions","$schema","title","description","$comment","default","examples","deprecated","readOnly","writeOnly"]
    ensure ((entries node).all fun (key,_) => annotations.contains key) "Use allOf beside a reference"
    return ← expand root (← Schema.resolve root (← ref.getStr?)) (depth+1)
  if node.getBool?.isOk then return node
  let mut fields := []
  let descend := fun v => expand root v (depth+1)
  for (k,v) in entries node do
    if ["definitions","$defs"].contains k then continue
    let value ←
      if ["properties","dependentSchemas"].contains k then do
        ensure v.getObj?.isOk "Expected a map of schemas"
        pure (Json.mkObj (← (entries v).mapM fun (key,x) => do pure (key, ← descend x)))
      else if ["oneOf","anyOf","allOf","prefixItems"].contains k then do
        pure (toJson (← (elements v).mapM descend))
      else if ["items","contains","additionalProperties","propertyNames","not","if","then","else"].contains k then
        descend v
      else pure v
    fields := (k,value) :: fields
  return Json.mkObj fields

/-<proposition>require a finite object schema at the typed boundary-/
def schemaFor (α : Type) [s : ToJSONSchema α] : Checked Json := do
  let spec ← expand s.spec s.spec 0
  ensure (field? spec "type" == some (.str "object")) "Expected an object schema"
  Schema.check spec
  return spec

/- IO -/

/-<proposition>generate required fields for each record declaration-/
private def deriveSchema (decls : Array Name) : CommandElabM Bool := do
  for decl in decls do
    unless isStructure (← getEnv) decl do return false
    let fields ← (getStructureFields (← getEnv) decl).mapM fun field => do
      let proj := mkIdent (decl ++ field)
      `(($(quote field.toString), fieldSchema $proj))
    let cmd ← `(instance : ToJSONSchema $(mkIdent decl) where
      spec := objectSchema [$fields,*]
      typeName := $(quote decl.toString))
    elabCommand cmd
  return true

initialize registerDerivingHandler ``ToJSONSchema deriveSchema

end Commander4
