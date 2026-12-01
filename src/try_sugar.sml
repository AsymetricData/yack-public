structure TrySugar =
struct
  datatype shape = ResultShape | OptionShape | ModuleShape of string

  fun moduleShape name =
    case String.fields (fn ch => ch = #".") name of
      [] => NONE
    | [single] =>
        if single = "result" orelse single = "option" then NONE
        else SOME (ModuleShape "")
    | segments =>
        SOME
          (ModuleShape
             (String.concatWith "."
                (List.take (segments, List.length segments - 1))))

  fun shapeOf ty =
    case ty of
      SOME (Ast.TyApp ("result", _)) => SOME ResultShape
    | SOME (Ast.TyApp ("option", _)) => SOME OptionShape
    | SOME (Ast.TyApp (name, _)) => moduleShape name
    | SOME (Ast.TyName name) => moduleShape name
    | _ => NONE

  type context =
    { shape : shape option
    , tail : bool
    }

  fun validate program =
    let
      val diagnostics = ref []

      fun report (code, message, span, notes, hints) =
        diagnostics :=
          Diag.error (code, message, span, notes, hints) :: !diagnostics

      fun reportMisplaced (span, message, hints) =
        report ("E2010", message, span, [], hints)

      fun reportMissingShape span =
        report
          ( "E2011"
          , "`?` needs the enclosing function to declare a `result` or `option` return type"
          , span
          , []
          , [ "annotate the return type, e.g. `: int result`"
            , "or define `M.try_none` / `M.try_error` and return `M.t`" ]
          )

      val rhsMessage = "`?` must be the whole right-hand side of a `val`"

      fun reportBlockValue span =
        reportMisplaced
          ( span
          , rhsMessage
          , [ "the block value is already a result/option; remove `?`" ]
          )

      fun reportNested span =
        reportMisplaced
          ( span
          , rhsMessage
          , [ "bind it first: `val x = ...?`" ]
          )

      fun simpleText expression =
        case expression of
          Ast.EVar (name, _) => SOME name
        | Ast.EField (field, base, _) =>
            (case simpleText base of
               SOME text => SOME (text ^ "." ^ field)
             | NONE => NONE)
        | Ast.ECall (name, arguments, _) =>
            let
              val parts = List.map simpleText arguments
              val missing =
                List.exists
                  (fn NONE => true | SOME _ => false)
                  parts
            in
              if missing then NONE
              else
                SOME
                  (name ^ " (" ^
                   String.concatWith ", "
                     (List.mapPartial
                        (fn SOME text => SOME text | NONE => NONE)
                        parts) ^ ")")
            end
        | _ => NONE

      fun pipeHint (left, right) =
        case (simpleText left, simpleText right) of
          (SOME leftText, SOME rightText) =>
            "write `(" ^ leftText ^ " |> " ^ rightText ^ ")?`"
        | _ => "write `(a |> f)?`"

      fun reportPipe (left, right, span) =
        reportMisplaced (span, rhsMessage, [pipeHint (left, right)])

      fun nonTail (context : context) =
        { shape = #shape context, tail = false }

      fun walkExpr (context : context, expression) =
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
                | Ast.IExpr expression =>
                    walkExpr (nonTail context, expression))
              parts
        | Ast.EBool _ => ()
        | Ast.EUnit _ => ()
        | Ast.EVar _ => ()
        | Ast.ECall (_, arguments, _) =>
            List.app
              (fn argument => walkExpr (nonTail context, argument))
              arguments
        | Ast.EBin ("|>", left, right, _) =>
            ( walkExpr (nonTail context, left)
            ; case right of
                Ast.ETry (operand, trySpan) =>
                  ( reportPipe (left, operand, trySpan)
                  ; walkExpr (nonTail context, operand)
                  )
              | _ => walkExpr (nonTail context, right)
            )
        | Ast.EBin (_, left, right, _) =>
            ( walkExpr (nonTail context, left)
            ; walkExpr (nonTail context, right)
            )
        | Ast.ENeg (operand, _) => walkExpr (nonTail context, operand)
        | Ast.ETry (operand, span) =>
            ( (if #tail context then reportBlockValue span
               else reportNested span)
            ;
              walkExpr (nonTail context, operand)
            )
        | Ast.ETryElse (operand, (_, fallback), span) =>
            ( (if #tail context then reportBlockValue span
               else reportNested span)
            ; walkExpr (nonTail context, operand)
            ; walkExpr (nonTail context, fallback)
            )
        | Ast.EIf (condition, thenBranch, elseBranch, _) =>
            ( walkExpr (nonTail context, condition)
            ; walkExpr (context, thenBranch)
            ; walkExpr (context, elseBranch)
            )
        | Ast.ELet (bindings, body, _) => walkBlock (context, bindings, body)
        | Ast.EArena (bindings, body, _) => walkBlock (context, bindings, body)
        | Ast.ERecord (fields, _) =>
            List.app
              (fn (_, value) => walkExpr (nonTail context, value))
              fields
        | Ast.ERecordUpdate (base, fields, _) =>
            ( walkExpr (nonTail context, base)
            ; List.app
                (fn (_, value) => walkExpr (nonTail context, value))
                fields
            )
        | Ast.EField (_, base, _) => walkExpr (nonTail context, base)
        | Ast.ETuple (values, _) =>
            List.app
              (fn value => walkExpr (nonTail context, value))
              values
        | Ast.ETupleIndex (_, base, _) => walkExpr (nonTail context, base)
        | Ast.ECase (scrutinee, branches, _) =>
            ( walkExpr (nonTail context, scrutinee)
            ; List.app
                (fn (_, guard, body) =>
                  ( case guard of
                      NONE => ()
                    | SOME condition => walkExpr (nonTail context, condition)
                  ; walkExpr (context, body)
                  ))
                branches
            )
        | Ast.EBorrow (_, _, operand, _) =>
            walkExpr (nonTail context, operand)
        | Ast.EFn (_, result, body, _) =>
            walkExpr ({ shape = shapeOf result, tail = true }, body)
        | Ast.EExtern _ => ()

      and walkBlock (context : context, bindings, body) =
        ( List.app (fn binding => walkBinding (context, binding)) bindings
        ; walkExpr (context, body)
        )

      and walkBinding (context : context, binding) =
        case binding of
          Ast.BVal {value, ...} => walkBoundValue (context, value)
        | Ast.BPat {value, ...} => walkBoundValue (context, value)
        | Ast.BFun {result, body, ...} =>
            walkExpr ({ shape = shapeOf result, tail = true }, body)
        | Ast.BGuard {value, fallback, ...} =>
            ( walkExpr (nonTail context, value)
            ;

              walkExpr (context, fallback)
            )

      and walkBoundValue (context : context, value) =
        case value of
          Ast.ETry (operand, span) =>
            let
              val _ =
                if not (#tail context) then
                  reportMisplaced
                    ( span
                    , "`?` would only leave the inner block, not the function"
                    , [ "use `guard` or `case`" ]
                    )
                else if not (case #shape context of
                               SOME _ => true
                             | NONE => false) then
                  reportMissingShape span
                else ()
            in
              walkExpr (nonTail context, operand)
            end
        | Ast.ETryElse (operand, (_, fallback), span) =>
            let
              val _ =
                if not (#tail context) then
                  reportMisplaced
                    ( span
                    , "`?:` would only leave the inner block, not the function"
                    , [ "use `guard` or `case`" ]
                    )
                else ()
            in
              walkExpr (nonTail context, operand);

              walkExpr (context, fallback)
            end
        | _ => walkExpr (nonTail context, value)

      fun walkDeclaration declaration =
        case declaration of
          Ast.DFun {result, body, ...} =>
            walkExpr ({ shape = shapeOf result, tail = true }, body)
        | Ast.DFunClause {result, body, ...} =>
            walkExpr ({ shape = shapeOf result, tail = true }, body)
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
end
