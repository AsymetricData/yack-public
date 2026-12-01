structure TryOracle =
struct

  datatype shape = ResultShape | OptionShape

  type t =
    { current : Ast.program
    , imports : (string * Ast.program) list
    , prelude : Ast.program
    }

  val empty : t = {current = [], imports = [], prelude = []}

  fun build {current, imports, prelude} : t =
    {current = current, imports = imports, prelude = prelude}

  fun shapeOfTy ty =
    case ty of
      Ast.TyApp ("result", _) => SOME ResultShape
    | Ast.TyApp ("option", _) => SOME OptionShape
    | Ast.TyName "result" => SOME ResultShape
    | Ast.TyName "option" => SOME OptionShape
    | _ => NONE

  fun shapeOfResult NONE = NONE
    | shapeOfResult (SOME ty) = shapeOfTy ty

  fun shapeOfFun (program, name) =
    let
      fun find [] = NONE
        | find (declaration :: rest) =
            (case declaration of
               Ast.DFun {name = candidate, result, ...} =>
                 if candidate = name then shapeOfResult result else find rest
             | Ast.DFunClause {name = candidate, result, ...} =>
                 if candidate = name then shapeOfResult result else find rest
             | _ => find rest)
    in
      find program
    end

  fun splitQualified name =
    case String.fields (fn ch => ch = #".") name of
      [] => NONE
    | [_] => NONE
    | first :: rest => SOME (first, String.concatWith "." rest)

  fun hasFunctionIn (program, name) =
    List.exists
      (fn declaration =>
         case declaration of
           Ast.DFun {name = candidate, ...} => candidate = name
         | Ast.DFunClause {name = candidate, ...} => candidate = name
         | _ => false)
      program

  fun hasFunction ({current, imports, prelude} : t, name) : bool =
    case splitQualified name of
      SOME (qualifier, member) =>
        (case List.find (fn (alias, _) => alias = qualifier) imports of
           SOME (_, program) => hasFunctionIn (program, member)
         | NONE => false)
    | NONE => hasFunctionIn (current, name) orelse hasFunctionIn (prelude, name)

  fun shapeOfCall ({current, imports, prelude} : t, name) : shape option =
    case splitQualified name of
      SOME (qualifier, member) =>
        (case List.find (fn (alias, _) => alias = qualifier) imports of
           SOME (_, program) => shapeOfFun (program, member)
         | NONE => NONE)
    | NONE =>
        (case shapeOfFun (current, name) of
           SOME shape => SOME shape
         | NONE =>
             (case shapeOfFun (prelude, name) of
                SOME shape => SOME shape
              | NONE =>

                  case List.find (fn (alias, _) => alias = name) imports of
                    SOME (_, program) => shapeOfFun (program, name)
                  | NONE => NONE))
end
