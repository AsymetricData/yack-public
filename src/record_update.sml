structure RecordUpdate =
struct
  type expressionTypes = (Diag.span * Types.ty) list

  fun sameSpan (left : Diag.span, right : Diag.span) =
    Pos.offset (#start left) = Pos.offset (#start right) andalso
    Pos.offset (#stop left) = Pos.offset (#stop right)

  fun typeAt (expressionTypes, span) =
    case List.find (fn (candidate, _) => sameSpan (candidate, span))
                   expressionTypes of
      SOME (_, ty) => SOME ty
    | NONE => NONE

  fun fieldNames ty =
    case Types.prune ty of
      Types.TRecord fields => List.map #1 fields
    | Types.TCon {fields, ...} => List.map #1 fields
    | _ => []

  fun isUpdate expression =
    case expression of
      Ast.ERecordUpdate _ => true
    | _ => false

  fun bindingHasUpdate binding =
    case binding of
      Ast.BVal {value, ...} => isUpdate value
    | Ast.BPat {value, ...} => isUpdate value
    | Ast.BFun {body, ...} => isUpdate body
    | Ast.BGuard {value, fallback, ...} =>
        isUpdate value orelse isUpdate fallback

  fun expressionHasUpdate expression =
    isUpdate expression orelse
    (case expression of
       Ast.EInterp (parts, _) =>
         List.exists
           (fn part =>
             case part of
               Ast.IText _ => false
             | Ast.IExpr expression => expressionHasUpdate expression)
           parts
     | Ast.ECall (_, arguments, _) => List.exists expressionHasUpdate arguments
     | Ast.EBin (_, left, right, _) =>
         expressionHasUpdate left orelse expressionHasUpdate right
     | Ast.ENeg (operand, _) => expressionHasUpdate operand
     | Ast.EIf (condition, thenBranch, elseBranch, _) =>
         expressionHasUpdate condition orelse
         expressionHasUpdate thenBranch orelse
         expressionHasUpdate elseBranch
     | Ast.ELet (bindings, body, _) =>
         List.exists bindingHasUpdate bindings orelse expressionHasUpdate body
     | Ast.EArena (bindings, body, _) =>
         List.exists bindingHasUpdate bindings orelse expressionHasUpdate body
     | Ast.ERecord (fields, _) =>
         List.exists (fn (_, value) => expressionHasUpdate value) fields
     | Ast.ERecordUpdate (base, fields, _) =>
         expressionHasUpdate base orelse
         List.exists (fn (_, value) => expressionHasUpdate value) fields
     | Ast.EField (_, base, _) => expressionHasUpdate base
     | Ast.ETuple (values, _) => List.exists expressionHasUpdate values
     | Ast.ETupleIndex (_, base, _) => expressionHasUpdate base
     | Ast.ECase (scrutinee, branches, _) =>
         expressionHasUpdate scrutinee orelse
         List.exists
           (fn (_, guard, body) =>
             (case guard of
                NONE => false
              | SOME condition => expressionHasUpdate condition) orelse
             expressionHasUpdate body)
           branches
     | Ast.ETry (operand, _) => expressionHasUpdate operand
     | Ast.ETryElse (operand, (_, fallback), _) =>
         expressionHasUpdate operand orelse expressionHasUpdate fallback
     | Ast.EBorrow (_, _, operand, _) => expressionHasUpdate operand
     | Ast.EFn (_, _, body, _) => expressionHasUpdate body
     | Ast.EExtern _ => false
     | _ => false)

  fun hasUpdate program =
    List.exists
      (fn declaration =>
        case declaration of
          Ast.DFun {body, ...} => expressionHasUpdate body
        | Ast.DFunClause {body, ...} => expressionHasUpdate body
        | _ => false)
      program

  fun patternBinds name pattern =
    case pattern of
      Ast.PVar (bound, _) => bound = name
    | Ast.PWildcard _ => false
    | Ast.PInt _ => false
    | Ast.PBool _ => false
    | Ast.PString (_, rest, _) =>
        (case rest of NONE => false | SOME tail => patternBinds name tail)
    | Ast.PBytes (_, rest, _) =>
        (case rest of NONE => false | SOME tail => patternBinds name tail)
    | Ast.PConstructor (_, argument, _) =>
        (case argument of NONE => false | SOME inner => patternBinds name inner)
    | Ast.PTuple (patterns, _) => List.exists (patternBinds name) patterns
    | Ast.PRecord (fields, _) =>
        List.exists (fn (_, inner) => patternBinds name inner) fields
    | Ast.POr (patterns, _) => List.exists (patternBinds name) patterns

  fun patternOptionBinds name pattern =
    case pattern of
      NONE => false
    | SOME inner => patternBinds name inner

  fun substituteChain (name, shadowed, expression) =
    if shadowed then NONE
    else
      case expression of
        Ast.EField (field, base, span) =>
          (case base of
             Ast.EVar (candidate, variableSpan) =>
               if candidate = name
               then SOME (Ast.EVar ("$ru." ^ field, Diag.syntheticSpan variableSpan))
               else NONE
           | _ =>
               (case substituteChain (name, shadowed, base) of
                  SOME base' => SOME (Ast.EField (field, base', span))
                | NONE => NONE))
      | _ => NONE

  fun substituteExpr (name, shadowed, expression) =
    case expression of
      Ast.EClosure _ => expression
    | Ast.EExt _ => raise Fail "record_update: unexpanded extension"
    | Ast.EField (field, base, span) =>
        (case substituteChain (name, shadowed, expression) of
           SOME replaced => replaced
         | NONE => Ast.EField (field, substituteExpr (name, shadowed, base), span))
    | Ast.EInterp (parts, span) =>
        Ast.EInterp
          ( List.map
              (fn part =>
                case part of
                  Ast.IText _ => part
                | Ast.IExpr inner => Ast.IExpr (substituteExpr (name, shadowed, inner)))
              parts
          , span
          )
    | Ast.ECall (callee, arguments, span) =>
        Ast.ECall
          ( callee
          , List.map (fn argument => substituteExpr (name, shadowed, argument)) arguments
          , span
          )
    | Ast.EBin (operator, left, right, span) =>
        Ast.EBin
          ( operator
          , substituteExpr (name, shadowed, left)
          , substituteExpr (name, shadowed, right)
          , span
          )
    | Ast.ENeg (operand, span) =>
        Ast.ENeg (substituteExpr (name, shadowed, operand), span)
    | Ast.EIf (condition, thenBranch, elseBranch, span) =>
        Ast.EIf
          ( substituteExpr (name, shadowed, condition)
          , substituteExpr (name, shadowed, thenBranch)
          , substituteExpr (name, shadowed, elseBranch)
          , span
          )
    | Ast.ELet (bindings, body, span) =>
        let
          val (bindings', after) = substituteBindings (name, shadowed, bindings)
        in
          Ast.ELet (bindings', substituteExpr (name, after, body), span)
        end
    | Ast.EArena (bindings, body, span) =>
        let
          val (bindings', after) = substituteBindings (name, shadowed, bindings)
        in
          Ast.EArena (bindings', substituteExpr (name, after, body), span)
        end
    | Ast.ERecord (fields, span) =>
        Ast.ERecord
          ( List.map
              (fn (field, value) => (field, substituteExpr (name, shadowed, value)))
              fields
          , span
          )
    | Ast.ERecordUpdate (base, fields, span) =>
        Ast.ERecordUpdate
          ( substituteExpr (name, shadowed, base)
          , List.map
              (fn (field, value) => (field, substituteExpr (name, shadowed, value)))
              fields
          , span
          )
    | Ast.ETuple (values, span) =>
        Ast.ETuple
          (List.map (fn value => substituteExpr (name, shadowed, value)) values, span)
    | Ast.ETupleIndex (index, base, span) =>
        Ast.ETupleIndex (index, substituteExpr (name, shadowed, base), span)
    | Ast.ECase (scrutinee, branches, span) =>
        Ast.ECase
          ( substituteExpr (name, shadowed, scrutinee)
          , List.map
              (fn (pattern, guard, body) =>
                let
                  val inner = shadowed orelse patternBinds name pattern
                in
                  ( pattern
                  , Option.map (fn condition => substituteExpr (name, inner, condition)) guard
                  , substituteExpr (name, inner, body)
                  )
                end)
              branches
          , span
          )
    | Ast.ETry (operand, span) =>
        Ast.ETry (substituteExpr (name, shadowed, operand), span)
    | Ast.ETryElse (operand, (fallbackName, fallback), span) =>
        Ast.ETryElse
          ( substituteExpr (name, shadowed, operand)
          , (fallbackName, substituteExpr (name, shadowed, fallback))
          , span
          )
    | Ast.EBorrow (mutable, consume, operand, span) =>
        Ast.EBorrow (mutable, consume, substituteExpr (name, shadowed, operand), span)
    | Ast.EFn (params, result, body, span) =>
        let
          val inner =
            shadowed orelse List.exists (fn param => #name param = name) params
        in
          Ast.EFn (params, result, substituteExpr (name, inner, body), span)
        end
    | Ast.EInt _ => expression
    | Ast.ENat _ => expression
    | Ast.EFloat _ => expression
    | Ast.EString _ => expression
    | Ast.EBool _ => expression
    | Ast.EUnit _ => expression
    | Ast.EVar _ => expression
    | Ast.EExtern _ => expression

  and substituteBinding (name, shadowed, binding) =
    case binding of
      Ast.BVal {name = bound, annot, value, span} =>
        ( Ast.BVal
            { name = bound, annot = annot
            , value = substituteExpr (name, shadowed, value), span = span }
        , shadowed orelse bound = name
        )
    | Ast.BPat {pattern, value, span} =>
        ( Ast.BPat
            { pattern = pattern
            , value = substituteExpr (name, shadowed, value)
            , span = span }
        , shadowed orelse patternBinds name pattern
        )
    | Ast.BFun {name = bound, nameSpan, params, result, body, span} =>
        let
          val inner =
            shadowed orelse bound = name orelse
            List.exists (fn param => #name param = name) params
        in
          ( Ast.BFun
              { name = bound, nameSpan = nameSpan, params = params, result = result
              , body = substituteExpr (name, inner, body), span = span }
          , shadowed orelse bound = name
          )
        end
    | Ast.BGuard {pattern, value, fallback, span} =>
        let
          val after = shadowed orelse patternOptionBinds name pattern
        in
          ( Ast.BGuard
              { pattern = pattern
              , value = substituteExpr (name, shadowed, value)
              , fallback = substituteExpr (name, after, fallback)
              , span = span }
          , after
          )
        end

  and substituteBindings (name, shadowed, bindings) =
    case bindings of
      [] => ([], shadowed)
    | binding :: rest =>
        let
          val (binding', after) = substituteBinding (name, shadowed, binding)
          val (rest', final) = substituteBindings (name, after, rest)
        in
          (binding' :: rest', final)
        end

  fun expandUpdate (expressionTypes, base, updates, span) =
    let
      val baseType =
        case typeAt (expressionTypes, Ast.exprSpan base) of
          SOME ty => ty
        | NONE => raise Fail "internal: record update base has no type"

      fun insert (name, []) = [name]
        | insert (name, other :: rest) =
            if name <= other then name :: other :: rest
            else other :: insert (name, rest)
      val names = List.foldl insert [] (fieldNames baseType)

      val baseName =
        case base of
          Ast.EVar (name, _) => SOME name
        | _ => NONE
      fun prepare value =
        let
          val expanded = expandExpr (expressionTypes, value)
        in
          case baseName of
            NONE => expanded
          | SOME name => substituteExpr (name, false, expanded)
        end

      fun indexValues (_, []) = []
        | indexValues (index, (field, value) :: rest) =
            (field, index, prepare value) :: indexValues (index + 1, rest)
      val indexed = indexValues (0, updates)
      fun indexOf field =
        case List.find (fn (candidate, _, _) => candidate = field) indexed of
          SOME (_, index, _) => index
        | NONE => raise Fail "internal: record update lost a field"

      fun patternField name =
        (name, Ast.PVar ("$ru." ^ name, Diag.syntheticSpan span))
      fun rebuiltField name =
        ( name
        , case List.find (fn (candidate, _, _) => candidate = name) indexed of
            SOME _ =>
              Ast.EVar ("$rv." ^ Int.toString (indexOf name), Diag.syntheticSpan span)
          | NONE => Ast.EVar ("$ru." ^ name, Diag.syntheticSpan span)
        )
      val pattern = Ast.PRecord (List.map patternField names, Diag.syntheticSpan span)
      val valueBindings =
        List.map
          (fn (_, index, value) =>
             Ast.BVal
               { name = "$rv." ^ Int.toString index
               , annot = NONE
               , value = value
               , span = Diag.syntheticSpan span
               })
          indexed
      val rebuilt =
        Ast.ERecord (List.map rebuiltField names, Diag.syntheticSpan span)
      val body = Ast.ELet (valueBindings, rebuilt, Diag.syntheticSpan span)
    in
      Ast.ECase
        ( expandExpr (expressionTypes, base)
        , [(pattern, NONE, body)]
        , Diag.syntheticSpan span
        )
    end

  and expandBinding (expressionTypes, binding) =
    case binding of
      Ast.BVal {name, annot, value, span} =>
        Ast.BVal {name = name, annot = annot, value = expandExpr (expressionTypes, value), span = span}
    | Ast.BPat {pattern, value, span} =>
        Ast.BPat {pattern = pattern, value = expandExpr (expressionTypes, value), span = span}
    | Ast.BFun {name, nameSpan, params, result, body, span} =>
        Ast.BFun
          { name = name, nameSpan = nameSpan, params = params, result = result
          , body = expandExpr (expressionTypes, body), span = span }
    | Ast.BGuard {pattern, value, fallback, span} =>
        Ast.BGuard
          { pattern = pattern
          , value = expandExpr (expressionTypes, value)
          , fallback = expandExpr (expressionTypes, fallback)
          , span = span }

  and expandExpr (expressionTypes, expression) =
    case expression of
      Ast.EClosure _ => expression
    | Ast.EExt _ => raise Fail "record_update: unexpanded extension"
    | Ast.ERecordUpdate (base, updates, span) =>
          expandUpdate (expressionTypes, base, updates, span)
    | Ast.EInterp (parts, span) =>
        Ast.EInterp
          ( List.map
              (fn part =>
                case part of
                  Ast.IText _ => part
                | Ast.IExpr expression =>
                    Ast.IExpr (expandExpr (expressionTypes, expression)))
              parts
          , span
          )
    | Ast.ECall (name, arguments, span) =>
        Ast.ECall (name, List.map (fn e => expandExpr (expressionTypes, e)) arguments, span)
    | Ast.EBin (operator, left, right, span) =>
        Ast.EBin
          ( operator
          , expandExpr (expressionTypes, left)
          , expandExpr (expressionTypes, right)
          , span
          )
    | Ast.ENeg (operand, span) =>
        Ast.ENeg (expandExpr (expressionTypes, operand), span)
    | Ast.EIf (condition, thenBranch, elseBranch, span) =>
        Ast.EIf
          ( expandExpr (expressionTypes, condition)
          , expandExpr (expressionTypes, thenBranch)
          , expandExpr (expressionTypes, elseBranch)
          , span
          )
    | Ast.ELet (bindings, body, span) =>
        Ast.ELet
          ( List.map (fn b => expandBinding (expressionTypes, b)) bindings
          , expandExpr (expressionTypes, body)
          , span
          )
    | Ast.EArena (bindings, body, span) =>
        Ast.EArena
          ( List.map (fn b => expandBinding (expressionTypes, b)) bindings
          , expandExpr (expressionTypes, body)
          , span
          )
    | Ast.ERecord (fields, span) =>
        Ast.ERecord
          ( List.map
              (fn (name, value) => (name, expandExpr (expressionTypes, value)))
              fields
          , span
          )
    | Ast.EField (field, base, span) =>
        Ast.EField (field, expandExpr (expressionTypes, base), span)
    | Ast.ETuple (values, span) =>
        Ast.ETuple (List.map (fn e => expandExpr (expressionTypes, e)) values, span)
    | Ast.ETupleIndex (index, base, span) =>
        Ast.ETupleIndex (index, expandExpr (expressionTypes, base), span)
    | Ast.ECase (scrutinee, branches, span) =>
        Ast.ECase
          ( expandExpr (expressionTypes, scrutinee)
          , List.map
              (fn (pattern, guard, body) =>
                ( pattern
                , Option.map (fn e => expandExpr (expressionTypes, e)) guard
                , expandExpr (expressionTypes, body)
                ))
              branches
          , span
          )
    | Ast.ETry (operand, span) =>
        Ast.ETry (expandExpr (expressionTypes, operand), span)
    | Ast.ETryElse (operand, (name, fallback), span) =>
        Ast.ETryElse
          ( expandExpr (expressionTypes, operand)
          , (name, expandExpr (expressionTypes, fallback))
          , span
          )
    | Ast.EBorrow (mutable, consume, operand, span) =>
        Ast.EBorrow (mutable, consume, expandExpr (expressionTypes, operand), span)
    | Ast.EFn (params, result, body, span) =>
        Ast.EFn (params, result, expandExpr (expressionTypes, body), span)
    | Ast.EInt _ => expression
    | Ast.ENat _ => expression
    | Ast.EFloat _ => expression
    | Ast.EString _ => expression
    | Ast.EBool _ => expression
    | Ast.EUnit _ => expression
    | Ast.EVar _ => expression
    | Ast.EExtern _ => expression

  fun expandDeclaration (expressionTypes, declaration) =
    case declaration of
      Ast.DFun {name, nameSpan, params, result, recursive, body, span,
                attributes} =>
        Ast.DFun
          { name = name, nameSpan = nameSpan, params = params, result = result
          , recursive = recursive
          , body = expandExpr (expressionTypes, body)
          , span = span, attributes = attributes }
    | Ast.DFunClause {name, nameSpan, params, result, recursive, body, span,
                      attributes} =>
        Ast.DFunClause
          { name = name, nameSpan = nameSpan, params = params, result = result
          , recursive = recursive
          , body = expandExpr (expressionTypes, body)
          , span = span, attributes = attributes }
    | _ => declaration

  fun expand (program, expressionTypes) =
    List.map (fn d => expandDeclaration (expressionTypes, d)) program
end
