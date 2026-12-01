structure LowerLookup =
struct
  fun lookupFunction (cx : LowerCtx.t) name =
    List.find (fn (candidate, _) => candidate = name) (#functions cx)

  fun lookupDataInfo (cx : LowerCtx.t) name =
    List.find (fn datatypeInfo => #name datatypeInfo = name) (#datatypes cx)

  fun lookupDataDefinition (cx : LowerCtx.t) name =
    List.find (fn definition => #name definition = name)
      (!(#dataDefinitions cx))

  fun lookupConstructor (cx : LowerCtx.t) name =
    let
      fun scan [] = NONE
        | scan (datatypeInfo :: rest) =
            (case List.find
                    (fn (constructor, _) => constructor = name)
                    (#constructors datatypeInfo) of
               SOME (_, argument) =>
                 SOME (datatypeInfo, name, argument)
             | NONE => scan rest)
    in
      scan (#datatypes cx)
    end

  fun lookupDeclaration (cx : LowerCtx.t) name =
    List.find
      (fn declaration =>
        case declaration of
          Ast.DFun {name = candidate, ...} => candidate = name
        | _ => false)
      (#program cx)

  fun lookupExpressionType (cx : LowerCtx.t) span =
    SpanTable.lookup (#expressionTypeTable cx, span)

  fun lookupBindingType (cx : LowerCtx.t) span =
    SpanTable.lookup (#bindingTypeTable cx, span)

  fun lookupCall (cx : LowerCtx.t) span =
    SpanTable.lookup (#callTable cx, span)

  fun lookupFunctionValue (cx : LowerCtx.t) span =
    SpanTable.lookup (#functionValueTable cx, span)

  fun lookupApplication (cx : LowerCtx.t) span =
    SpanTable.lookup (#applicationTable cx, span)

  fun lookupExternRecord (cx : LowerCtx.t) name =
    case List.find
           (fn declaration =>
             case declaration of
               Ast.DExternRecord {name = candidate, ...} => candidate = name
             | _ => false)
           (#program cx) of
      SOME (Ast.DExternRecord {size, fields, ...}) =>
        SOME (size, List.map (fn (field, _, offset) => (field, offset)) fields)
    | _ => NONE

  fun lookupFunEnv (cx : LowerCtx.t) name =
    case List.find (fn (candidate, _) => candidate = name)
           (!(#currentFunEnv cx)) of
      SOME (_, target) => SOME target
    | NONE => NONE
end
