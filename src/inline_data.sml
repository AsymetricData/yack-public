structure InlineData =
struct

  val enabled = ref true

  val names : (string * Ir.ty list) list ref = ref []

  fun reset () = names := []

  fun isCandidate (definition : Ir.dataDef) =
    #prelude definition andalso
    (case (#sourceName definition, #constructors definition) of
       ("option", [("None", NONE), ("Some", SOME _)]) => true
     | ("result", [("Ok", SOME _), ("Error", SOME _)]) => true
     | _ => false)

  fun register (definition : Ir.dataDef) =
    if !enabled andalso isCandidate definition andalso
       not (List.exists (fn (n, _) => n = #name definition) (!names))
    then
      names :=
        (#name definition, List.mapPartial #2 (#constructors definition))
        :: !names
    else ()

  fun isInline name = List.exists (fn (n, _) => n = name) (!names)

  fun payloadTypes name =
    case List.find (fn (n, _) => n = name) (!names) of
      SOME (_, types) => types
    | NONE => []

  fun isInlineTy (Ir.TData (name, _, _)) = isInline name
    | isInlineTy _ = false
end
