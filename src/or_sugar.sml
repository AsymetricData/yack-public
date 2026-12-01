structure OrSugar =
struct
  fun sortNames names =
    let
      fun insert name [] = [name]
        | insert name (bound :: rest) =
            if String.compare (name, bound) = LESS then name :: bound :: rest
            else bound :: insert name rest
    in
      List.foldr (fn (name, sorted) => insert name sorted) [] names
    end

  fun patternNames pattern =
    case pattern of
      Ast.PVar (name, _) => [name]
    | Ast.PWildcard _ => []
    | Ast.PInt _ => []
    | Ast.PBool _ => []
    | Ast.PString (_, rest, _) =>
        (case rest of SOME inner => patternNames inner | NONE => [])
    | Ast.PBytes (_, rest, _) =>
        (case rest of SOME inner => patternNames inner | NONE => [])
    | Ast.PConstructor (_, argument, _) =>
        (case argument of SOME inner => patternNames inner | NONE => [])
    | Ast.PTuple (patterns, _) => List.concat (List.map patternNames patterns)
    | Ast.PRecord (fields, _) =>
        List.concat
          (List.map (fn (_, inner) => patternNames inner) fields)
    | Ast.POr (alternatives, _) =>
        List.concat (List.map patternNames alternatives)

  fun validate program =
    let
      val diagnostics = ref []

      fun report (message, span, notes, hints) =
        diagnostics :=
          Diag.error ("E2014", message, span, notes, hints) :: !diagnostics

      fun reportMisplaced span =
        report
          ( "an or-pattern is only allowed at the top of a case branch"
          , span
          , []
          , [ "write one case branch per alternative"
            , "for a nested pattern, write two cases instead"
            ]
          )

      fun checkNames alternatives =
        case alternatives of
          [] => ()
        | reference :: rest =>
            let
              val expected = sortNames (patternNames reference)
              fun missingFrom names =
                List.find
                  (fn name =>
                    not (List.exists (fn bound => bound = name) names))
                  expected
            in
              List.app
                (fn alternative =>
                  case missingFrom (patternNames alternative) of
                    NONE => ()
                  | SOME name =>
                      report
                        ( "every alternative of an or-pattern must bind the same names"
                        , Ast.patternSpan alternative
                        , [ "`" ^ name ^
                            "` is bound by another alternative but not by this one"
                          ]
                        , [ "write one case branch per alternative"
                          , "or bind `" ^ name ^ "` in this alternative too"
                          ]
                        ))
                rest
            end

      fun walkPattern (top, pattern) =
        case pattern of
          Ast.POr (alternatives, span) =>
            ( (if top then checkNames alternatives else reportMisplaced span)
            ; List.app (fn alternative => walkPattern (false, alternative))
                alternatives
            )
        | Ast.PString (_, SOME inner, _) => walkPattern (false, inner)
        | Ast.PBytes (_, SOME inner, _) => walkPattern (false, inner)
        | Ast.PConstructor (_, SOME inner, _) => walkPattern (false, inner)
        | Ast.PTuple (patterns, _) =>
            List.app (fn inner => walkPattern (false, inner)) patterns
        | Ast.PRecord (fields, _) =>
            List.app (fn (_, inner) => walkPattern (false, inner)) fields
        | _ => ()

      and walkExpr expression =
        case expression of
          Ast.EClosure _ => ()
        | Ast.EInt _ => ()
        | Ast.ENat _ => ()
        | Ast.EFloat _ => ()
        | Ast.EString _ => ()
        | Ast.EExt _ => ()
        | Ast.EInterp (parts, _) =>
            List.app
              (fn part =>
                case part of
                  Ast.IText _ => ()
                | Ast.IExpr inner => walkExpr inner)
              parts
        | Ast.EBool _ => ()
        | Ast.EUnit _ => ()
        | Ast.EVar _ => ()
        | Ast.ECall (_, arguments, _) => List.app walkExpr arguments
        | Ast.EBin (_, left, right, _) => (walkExpr left; walkExpr right)
        | Ast.ENeg (operand, _) => walkExpr operand
        | Ast.EIf (condition, thenBranch, elseBranch, _) =>
            (walkExpr condition; walkExpr thenBranch; walkExpr elseBranch)
        | Ast.ELet (bindings, body, _) => (List.app walkBinding bindings; walkExpr body)
        | Ast.EArena (bindings, body, _) => (List.app walkBinding bindings; walkExpr body)
        | Ast.ERecord (fields, _) =>
            List.app (fn (_, value) => walkExpr value) fields
        | Ast.ERecordUpdate (base, fields, _) =>
            (walkExpr base; List.app (fn (_, value) => walkExpr value) fields)
        | Ast.EField (_, base, _) => walkExpr base
        | Ast.ETuple (values, _) => List.app walkExpr values
        | Ast.ETupleIndex (_, base, _) => walkExpr base
        | Ast.ECase (scrutinee, branches, _) =>
            ( walkExpr scrutinee
            ; List.app
                (fn (pattern, guard, body) =>
                  ( walkPattern (true, pattern)
                  ; (case guard of NONE => () | SOME condition => walkExpr condition)
                  ; walkExpr body
                  ))
                branches
            )
        | Ast.ETry (operand, _) => walkExpr operand
        | Ast.ETryElse (operand, (_, fallback), _) => (walkExpr operand; walkExpr fallback)
        | Ast.EBorrow (_, _, operand, _) => walkExpr operand
        | Ast.EFn (_, _, body, _) => walkExpr body
        | Ast.EExtern _ => ()

      and walkBinding binding =
        case binding of
          Ast.BVal {value, ...} => walkExpr value
        | Ast.BPat {pattern, value, ...} =>
            (walkPattern (false, pattern); walkExpr value)
        | Ast.BFun {body, ...} => walkExpr body
        | Ast.BGuard {pattern, value, fallback, ...} =>
            ( (case pattern of NONE => () | SOME p => walkPattern (false, p))
            ; walkExpr value
            ; walkExpr fallback
            )

      fun walkDeclaration declaration =
        case declaration of
          Ast.DFun {body, ...} => walkExpr body
        | Ast.DFunClause {params, body, ...} =>
            ( List.app (fn (pattern, _) => walkPattern (false, pattern)) params
            ; walkExpr body
            )
        | Ast.DType _ => ()
        | Ast.DAlias _ => ()
        | Ast.DDatatype _ => ()
        | Ast.DImport _ => ()
        | Ast.DExternRecord _ => ()
        | Ast.DExternType _ => ()
    in
      List.app walkDeclaration program;
      List.rev (!diagnostics)
    end

  fun sanitizePattern pattern =
    case pattern of
      Ast.POr (alternatives, _) => sanitizePattern (List.hd alternatives)
    | Ast.PString (literal, rest, span) =>
        Ast.PString (literal, Option.map sanitizePattern rest, span)
    | Ast.PBytes (bytes, rest, span) =>
        Ast.PBytes (bytes, Option.map sanitizePattern rest, span)
    | Ast.PConstructor (name, argument, span) =>
        Ast.PConstructor (name, Option.map sanitizePattern argument, span)
    | Ast.PTuple (patterns, span) =>
        Ast.PTuple (List.map sanitizePattern patterns, span)
    | Ast.PRecord (fields, span) =>
        Ast.PRecord
          (List.map (fn (name, inner) => (name, sanitizePattern inner)) fields, span)
    | _ => pattern

  fun sanitizeBinding binding =
    case binding of
      Ast.BVal {name, annot, value, span} =>
        Ast.BVal {name = name, annot = annot, value = sanitizeExpr value, span = span}
    | Ast.BPat {pattern, value, span} =>
        Ast.BPat
          { pattern = sanitizePattern pattern
          , value = sanitizeExpr value
          , span = span
          }
    | Ast.BFun {name, nameSpan, params, result, body, span} =>
        Ast.BFun
          { name = name, nameSpan = nameSpan, params = params
          , result = result, body = sanitizeExpr body, span = span
          }
    | Ast.BGuard {pattern, value, fallback, span} =>
        Ast.BGuard
          { pattern = Option.map sanitizePattern pattern
          , value = sanitizeExpr value
          , fallback = sanitizeExpr fallback
          , span = span
          }

  and sanitizeExpr expression =
    case expression of
      Ast.EClosure _ => expression
    | Ast.EInt _ => expression
    | Ast.ENat _ => expression
    | Ast.EFloat _ => expression
    | Ast.EString _ => expression
    | Ast.EExt (name, payload, span) => Ast.EExt (name, payload, span)
    | Ast.EInterp (parts, span) =>
        Ast.EInterp
          ( List.map
              (fn part =>
                case part of
                  Ast.IText _ => part
                | Ast.IExpr inner => Ast.IExpr (sanitizeExpr inner))
              parts
          , span
          )
    | Ast.EBool _ => expression
    | Ast.EUnit _ => expression
    | Ast.EVar _ => expression
    | Ast.ECall (name, arguments, span) =>
        Ast.ECall (name, List.map sanitizeExpr arguments, span)
    | Ast.EBin (operator, left, right, span) =>
        Ast.EBin (operator, sanitizeExpr left, sanitizeExpr right, span)
    | Ast.ENeg (operand, span) => Ast.ENeg (sanitizeExpr operand, span)
    | Ast.EIf (condition, thenBranch, elseBranch, span) =>
        Ast.EIf
          ( sanitizeExpr condition
          , sanitizeExpr thenBranch
          , sanitizeExpr elseBranch
          , span
          )
    | Ast.ELet (bindings, body, span) =>
        Ast.ELet (List.map sanitizeBinding bindings, sanitizeExpr body, span)
    | Ast.EArena (bindings, body, span) =>
        Ast.EArena (List.map sanitizeBinding bindings, sanitizeExpr body, span)
    | Ast.ERecord (fields, span) =>
        Ast.ERecord
          (List.map (fn (name, value) => (name, sanitizeExpr value)) fields, span)
    | Ast.ERecordUpdate (base, fields, span) =>
        Ast.ERecordUpdate
          ( sanitizeExpr base
          , List.map (fn (name, value) => (name, sanitizeExpr value)) fields
          , span
          )
    | Ast.EField (field, base, span) =>
        Ast.EField (field, sanitizeExpr base, span)
    | Ast.ETuple (values, span) =>
        Ast.ETuple (List.map sanitizeExpr values, span)
    | Ast.ETupleIndex (index, base, span) =>
        Ast.ETupleIndex (index, sanitizeExpr base, span)
    | Ast.ECase (scrutinee, branches, span) =>
        Ast.ECase
          ( sanitizeExpr scrutinee
          , List.map
              (fn (pattern, guard, body) =>
                ( sanitizePattern pattern
                , Option.map sanitizeExpr guard
                , sanitizeExpr body
                ))
              branches
          , span
          )
    | Ast.ETry (operand, span) => Ast.ETry (sanitizeExpr operand, span)
    | Ast.ETryElse (operand, (name, fallback), span) =>
        Ast.ETryElse (sanitizeExpr operand, (name, sanitizeExpr fallback), span)
    | Ast.EBorrow (mutable, ampersand, operand, span) =>
        Ast.EBorrow (mutable, ampersand, sanitizeExpr operand, span)
    | Ast.EFn (params, result, body, span) =>
        Ast.EFn (params, result, sanitizeExpr body, span)
    | Ast.EExtern _ => expression

  fun sanitize program =
    List.map
      (fn declaration =>
        case declaration of
          Ast.DFun {name, nameSpan, params, result, recursive, body, span, attributes} =>
            Ast.DFun
              { name = name, nameSpan = nameSpan, params = params
              , result = result, recursive = recursive
              , body = sanitizeExpr body, span = span
              , attributes = attributes
              }
        | Ast.DFunClause
            {name, nameSpan, params, result, recursive, body, span, attributes} =>
            Ast.DFunClause
              { name = name, nameSpan = nameSpan
              , params =
                  List.map
                    (fn (pattern, annot) =>
                      (sanitizePattern pattern, annot))
                    params
              , result = result, recursive = recursive
              , body = sanitizeExpr body, span = span
              , attributes = attributes
              }
        | _ => declaration)
      program
end
