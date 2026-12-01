structure Desugar =
struct
  val arenaCounter = ref 0
  val tryCounter = ref 0

  fun freshArenaName prefix =
    let
      val index = !arenaCounter
      val _ = arenaCounter := index + 1
    in
      prefix ^ Int.toString index
    end

  fun freshTryName prefix =
    let
      val index = !tryCounter
      val _ = tryCounter := index + 1
    in
      prefix ^ Int.toString index
    end

  fun decodeInterpText text =
    let
      fun loop [] = []
        | loop (#"\\" :: escaped :: rest) =
            (case escaped of
               #"n" => #"\n" :: loop rest
             | #"t" => #"\t" :: loop rest
             | #"r" => #"\r" :: loop rest
             | #"\\" => #"\\" :: loop rest
             | #"\"" => #"\"" :: loop rest
             | #"$" => #"$" :: loop rest
             | #"0" => #"\000" :: loop rest

             | _ => escaped :: loop rest)
        | loop (character :: rest) = character :: loop rest
    in
      String.implode (loop (String.explode text))
    end

  val tryShape : TrySugar.shape option ref = ref NONE

  datatype siteKind = Propagate | Fallback

  val trySites : (Diag.span * TrySugar.shape * siteKind) list ref = ref []

  fun withShape (shape, thunk) =
    let
      val previous = !tryShape
      val _ = tryShape := shape
      val result = thunk ()
    in
      tryShape := previous;
      result
    end

  val tryOracle : TryOracle.t ref = ref TryOracle.empty

  val tryLocals : (string * TrySugar.shape option) list ref = ref []
  val tryDiagnostics : Diag.t list ref = ref []

  fun withLocals (locals, thunk) =
    let
      val previous = !tryLocals
      val _ = tryLocals := locals @ previous
      val result = thunk ()
    in
      tryLocals := previous;
      result
    end

  fun shapeOfTy ty =
    case TrySugar.shapeOf (SOME ty) of
      SOME shape => SOME shape
    | NONE => NONE

  fun annotShape NONE = NONE
    | annotShape (SOME ty) = shapeOfTy ty

  fun subPatternNames NONE = []
    | subPatternNames (SOME pattern) = patternNames pattern

  and patternNames (pattern : Ast.pattern) : string list =
    case pattern of
      Ast.PVar (name, _) => [name]
    | Ast.PWildcard _ => []
    | Ast.PInt _ => []
    | Ast.PBool _ => []
    | Ast.PString (_, rest, _) => subPatternNames rest
    | Ast.PBytes (_, rest, _) => subPatternNames rest
    | Ast.PConstructor (_, argument, _) => subPatternNames argument
    | Ast.PTuple (patterns, _) => List.concat (List.map patternNames patterns)
    | Ast.PRecord (fields, _) =>
        List.concat (List.map (fn (_, p) => patternNames p) fields)
    | Ast.POr (patterns, _) => List.concat (List.map patternNames patterns)

  fun unknownLocals pattern =
    List.map (fn name => (name, NONE)) (patternNames pattern)

  fun localsOfParams (params : Ast.param list) =
    List.map (fn {name, annot, ...} => (name, annotShape annot)) params

  fun localsOfClauseParams (params : (Ast.pattern * Ast.ty option) list) =
    List.concat
      (List.map
         (fn (Ast.PVar (name, _), annot) => [(name, annotShape annot)]
          | (pattern, _) => unknownLocals pattern)
         params)

  fun withFunction (params, result, thunk) =
    withLocals
      (localsOfParams params,
       fn () => withShape (TrySugar.shapeOf result, thunk))

  fun toTryShape shape =
    case shape of
      TryOracle.ResultShape => TrySugar.ResultShape
    | TryOracle.OptionShape => TrySugar.OptionShape

  fun operandShape operand =
    case operand of
      Ast.ECall (name, _, _) =>
        Option.map toTryShape (TryOracle.shapeOfCall (!tryOracle, name))
    | Ast.EBin ("|>", _, Ast.ECall (name, _, _), _) =>
        Option.map toTryShape (TryOracle.shapeOfCall (!tryOracle, name))
    | Ast.EVar (name, _) =>

        (case List.find (fn (candidate, _) => candidate = name) (!tryLocals) of
           SOME (_, shape) => shape
         | NONE => NONE)
    | _ => NONE

  datatype operandKind = OperandResult | OperandOption | OperandUnknown

  fun protocolOperandShape shape =
    case shape of
      NONE => OperandUnknown
    | SOME TrySugar.ResultShape => OperandResult
    | SOME TrySugar.OptionShape => OperandOption
    | SOME (TrySugar.ModuleShape _) => OperandUnknown

  fun reportUnknownOperand span =
    tryDiagnostics :=
      Diag.error
        ( "E2020"
        , "cannot tell whether this is an `option` or a `result`"
        , span
        , [ "the enclosing function returns through `try_none` / `try_error`," ^
            " so `?` needs the operand shape" ]
        , [ "annotate it first: `val r : T option = ...` then `val x = r?`" ]
        ) :: !tryDiagnostics

  fun protocolName (path, suffix) =
    (if path = "" then "" else path ^ ".") ^ suffix

  fun reportMissingProtocol (span, name) =
    tryDiagnostics :=
      Diag.error
        ( "E2011"
        , "`?` needs the enclosing function to declare a `result` or `option` return type"
        , span
        , []
        , [ "annotate the return type, e.g. `: int result`"
          , "or define `" ^ name ^ "`"
          ]
        ) :: !tryDiagnostics

  fun desugarProgram (oracle : TryOracle.t, program) =
    let
      val _ = tryOracle := oracle
      val _ = tryLocals := []
      val _ = tryDiagnostics := []
      val _ = trySites := []
      fun takeClauses name acc
            ((clause as Ast.DFunClause {name = candidate, ...}) :: rest) =
            if candidate = name then takeClauses name (clause :: acc) rest
            else (List.rev acc, clause :: rest)
        | takeClauses _ acc rest = (List.rev acc, rest)
      fun loop [] = []
        | loop ((first as Ast.DFunClause {name, params, ...}) :: rest) =
            if List.null params then
              desugarClauses name [first] :: loop rest
            else
              let
                val (clauses, remaining) = takeClauses name [first] rest
              in
                desugarClauses name clauses :: loop remaining
              end
        | loop (declaration :: rest) =
            desugarDeclaration declaration :: loop rest
    in
      (loop program, List.rev (!trySites), List.rev (!tryDiagnostics))
    end

  and desugarClauses name clauses =
    let
      fun clauseParts (Ast.DFunClause {nameSpan, params, result, body, span, ...}) =
        ( params
        , result
        , withLocals
            (localsOfClauseParams params,
             fn () => withShape (TrySugar.shapeOf result, fn () => desugarExpr body))
        , span
        , nameSpan
        )
        | clauseParts _ = raise Fail "desugar: expected a function clause"
      val recursive =
        List.exists
          (fn Ast.DFunClause {recursive, ...} => recursive
            | _ => raise Fail "desugar: expected a function clause")
          clauses
      val parts = List.map clauseParts clauses
      val (firstParams, _, _, firstSpan, firstNameSpan) = List.hd parts
      val arity = List.length firstParams
      val direct =
        arity = 0 orelse
        (List.length parts = 1 andalso
         List.all (fn (Ast.PVar _, _) => true | _ => false) firstParams)
      fun resultOf [] = NONE
        | resultOf ((_, result, _, _, _) :: rest) =
            (case result of SOME _ => result | NONE => resultOf rest)
      val result = resultOf parts
      fun annotationAt index params =
        case List.nth (params, index) handle _ => (Ast.PWildcard firstSpan, NONE) of
          (_, SOME ty) => SOME ty
        | (_, NONE) => NONE

      fun specificity pattern =
        case pattern of
          Ast.PWildcard _ => 0
        | Ast.PVar _ => 0
        | Ast.PInt _ => 1
        | Ast.PBool _ => 1
        | Ast.PString (_, NONE, _) => 1
        | Ast.PString (_, SOME rest, _) => 1 + specificity rest
        | Ast.PBytes (_, NONE, _) => 1
        | Ast.PBytes (_, SOME rest, _) => 1 + specificity rest
        | Ast.PConstructor (_, NONE, _) => 1
        | Ast.PConstructor (_, SOME argument, _) =>
            1 + specificity argument
        | Ast.PTuple (patterns, _) =>
            List.foldl
              (fn (pattern, total) => total + specificity pattern)
              0
              patterns
        | Ast.PRecord (fields, _) =>
            List.foldl
              (fn ((_, pattern), total) => total + specificity pattern)
              0
              fields
        | Ast.POr _ => raise Fail "internal: POr after desugar"
    in
      if direct then
        let
          val (params, _, body, span, nameSpan) = List.hd parts
          val params' =
            List.map
              (fn (Ast.PVar (paramName, paramSpan), annot) =>
                    {name = paramName, annot = annot, span = paramSpan}
                | (_, _) =>
                    {name = "__arg", annot = NONE, span = firstSpan})
              params
        in
          Ast.DFun
            { name = name
            , nameSpan = nameSpan
            , params = params'
            , result = result
            , recursive = recursive
            , body = body
            , span = span
            , attributes =
                List.concat
                  (List.map
                     (fn Ast.DFunClause {attributes, ...} => attributes
                       | _ => [])
                     clauses)
            }
        end
      else
        let
          val params' =
            List.tabulate
              (arity, fn index =>
                { name = "__arg" ^ Int.toString index
                , annot = annotationAt index firstParams
                , span = Diag.syntheticSpan firstSpan
                })
          val arguments =
            List.tabulate
              (arity, fn index =>
                Ast.EVar ("__arg" ^ Int.toString index,
                          Diag.syntheticSpan firstSpan))
          val scrutinee =
            case arguments of
              [argument] => argument
            | _ => Ast.ETuple (arguments, Diag.syntheticSpan firstSpan)
          fun makeBranch (params, _, body, clauseSpan, _) =
            let
              val patterns = List.map (fn (pattern, _) => pattern) params

              val base =
                case params of
                  (pattern, _) :: _ => Ast.patternSpan pattern
                | [] => clauseSpan
              val pattern =
                case patterns of
                  [single] => single
                | _ => Ast.PTuple (patterns, Diag.syntheticSpan base)
            in
              (pattern, NONE, body)
            end
          fun clauseSpecificity params =
            List.foldl
              (fn ((pattern, _), total) => total + specificity pattern)
              0
              params
          fun insertClause
                (clause as (left, _, _, _, _),
                 (next as (right, _, _, _, _)) :: rest) =
                if clauseSpecificity left > clauseSpecificity right then
                  clause :: next :: rest
                else
                  next :: insertClause (clause, rest)
            | insertClause (clause, []) = [clause]
          val orderedParts =
            List.foldl
              (fn (clause, ordered) => insertClause (clause, ordered))
              []
              parts
          val branches = List.map makeBranch orderedParts
        in
          Ast.DFun
            { name = name
            , nameSpan = firstNameSpan
            , params = params'
            , result = result
            , recursive = recursive
            , body =
                Ast.ECase
                  (scrutinee, branches, Diag.syntheticSpan firstSpan)
            , span = firstSpan
            , attributes =
                List.concat
                  (List.map
                     (fn Ast.DFunClause {attributes, ...} => attributes
                       | _ => [])
                     clauses)
            }
        end
    end

  and desugarDeclaration declaration =
    case declaration of
      Ast.DFun { name, nameSpan, params, result, recursive, body, span, attributes } =>
        Ast.DFun
          { name = name
          , nameSpan = nameSpan
          , params = params
          , result = result
          , recursive = recursive
          , body = withFunction (params, result, fn () => desugarExpr body)
          , span = span
          , attributes = attributes
          }
    | Ast.DFunClause {name, nameSpan, params, result, recursive, body, span, attributes} =>
        desugarClauses name
          [Ast.DFunClause
             {name = name, nameSpan = nameSpan, params = params,
              result = result, recursive = recursive, body = body, span = span,
              attributes = attributes}]
    | Ast.DType _ => declaration
    | Ast.DAlias _ => declaration
    | Ast.DDatatype _ => declaration
    | Ast.DImport _ => declaration
    | Ast.DExternRecord _ => declaration
    | Ast.DExternType _ => declaration

  and desugarExpr expression =
    case expression of

      Ast.EClosure _ => expression
    | Ast.EInt _ => expression
    | Ast.ENat _ => expression
    | Ast.EFloat _ => expression
    | Ast.EString _ => expression
    | Ast.EExt (name, payload, span) => Ast.EExt (name, payload, span)
    | Ast.EInterp (parts, span) =>
        let
          datatype segment = SegText of string | SegValue of Ast.expr

          fun interpolate expression =
            let
              val value = desugarExpr expression

              fun borrowed value =
                Ast.EBorrow
                  (false, false, value, Diag.syntheticSpan (Ast.exprSpan value))
            in
              case value of
                Ast.EVar _ => borrowed value
              | Ast.EField _ => borrowed value
              | _ => value
            end
          val segments =
            List.map
              (fn part =>
                case part of
                  Ast.IText raw => SegText (decodeInterpText raw)
                | Ast.IExpr expression => SegValue (interpolate expression))
              parts
          val values =
            List.foldr
              (fn (SegValue value, acc) => value :: acc
                | (SegText _, acc) => acc)
              [] segments
          fun escapePercent text =
            String.translate (fn #"%" => "%%" | ch => String.str ch) text

          val format =
            String.concat
              (List.map
                 (fn SegText text =>
                      if List.null values then text else escapePercent text
                   | SegValue _ => "%s")
                 segments)
        in
          case values of
            [] => Ast.EString (format, span)
          | [value] =>
              Ast.ECall ("sprintf", [Ast.EString (format, span), value], span)
          | _ =>
              Ast.ECall
                ( "sprintf"
                , [Ast.EString (format, span), Ast.ETuple (values, span)]
                , span
                )
        end
    | Ast.EBool _ => expression
    | Ast.EUnit _ => expression
    | Ast.EVar _ => expression
    | Ast.ECall (name, arguments, span) =>
        Ast.ECall (name, List.map desugarExpr arguments, span)
    | Ast.EBin ("::", head, tail, span) =>
        Ast.ECall
          ( "Cons"
          , [ Ast.ETuple
                ( [desugarExpr head, desugarExpr tail]
                , Diag.syntheticSpan span
                )
            ]
          , span
          )
    | Ast.EBin ("|>", left, right, span) =>
        desugarPipe (desugarExpr left, desugarExpr right, span)

    | Ast.EBin (operator, left, right, span) =>
        if operator = "&&" orelse operator = "andalso" then
          Ast.EIf
            ( desugarExpr left
            , desugarExpr right
            , Ast.EBool (false, Diag.syntheticSpan span)
            , span
            )
        else if operator = "||" orelse operator = "orelse" then
          Ast.EIf
            ( desugarExpr left
            , Ast.EBool (true, Diag.syntheticSpan span)
            , desugarExpr right
            , span
            )

        else if Ast.isBuiltinInfixOperator operator then
          Ast.EBin (operator, desugarExpr left, desugarExpr right, span)
        else
          Ast.ECall
            ( "(" ^ operator ^ ")"
            , [desugarExpr left, desugarExpr right]
            , span
            )
    | Ast.ENeg (operand, span) =>
        Ast.ENeg (desugarExpr operand, span)

    | Ast.ETry (expression, _) => desugarExpr expression
    | Ast.ETryElse (expression, (_, fallback), _) =>
        (desugarExpr fallback; desugarExpr expression)
    | Ast.EIf (condition, thenBranch, elseBranch, span) =>
        Ast.EIf
          ( desugarExpr condition
          , desugarExpr thenBranch
          , desugarExpr elseBranch
          , span
          )
    | Ast.ELet (bindings, body, _) =>
        desugarBindings bindings body
    | Ast.EArena (bindings, body, span) =>
        let
          val enterSpan = Diag.syntheticSpan span
          val keepSpan = Diag.syntheticSpan span
          val leaveSpan = Diag.syntheticSpan span
          val enterName = freshArenaName "__yack_arena_enter_"
          val resultName = freshArenaName "__yack_arena_result_"
          val leaveName = freshArenaName "__yack_arena_leave_"
          fun synthBinding name value bindingSpan =
            Ast.BVal
              { name = name
              , annot = NONE
              , value = value
              , span = bindingSpan
              }
          val scoped = desugarBindings bindings body

          val kept =
            Ast.ECall ("arena_keep", [scoped], keepSpan)
          val resultBinding =
            synthBinding resultName kept span
          val leaveBinding =
            synthBinding leaveName
              (Ast.ECall ("sys.scratch_leave", [], leaveSpan))
              leaveSpan
          val returned = Ast.EVar (resultName, span)
          val leaveScope =
            Ast.ELet
              ( [ resultBinding, leaveBinding ]
              , returned
              , span
              )
          val enterBinding =
            synthBinding enterName
              (Ast.ECall ("sys.scratch_enter_all", [], enterSpan))
              enterSpan
        in
          Ast.ELet ([enterBinding], leaveScope, span)
        end
    | Ast.ERecord (fields, span) =>

        let
          fun insert (field, []) = [field]
            | insert (field as (name, _), (other as (otherName, _)) :: rest) =
                if name <= otherName then field :: other :: rest
                else other :: insert (field, rest)
        in
          Ast.ERecord
            (List.foldl insert []
               (List.map (fn (name, value) => (name, desugarExpr value)) fields),
             span)
        end
    | Ast.ERecordUpdate (base, fields, span) =>
        Ast.ERecordUpdate
          ( desugarExpr base
          , List.map (fn (name, value) => (name, desugarExpr value)) fields
          , span
          )
    | Ast.EField (field, base, span) =>
        Ast.EField (field, desugarExpr base, span)
    | Ast.ETuple (values, span) =>
        Ast.ETuple (List.map desugarExpr values, span)
    | Ast.ETupleIndex (index, base, span) =>
        Ast.ETupleIndex (index, desugarExpr base, span)
    | Ast.ECase (scrutinee, branches, span) =>
        Ast.ECase
          ( desugarExpr scrutinee
          , List.concat
              (List.map
                 (fn (pattern, guard, body) =>

                   case pattern of
                     Ast.POr (alternatives, _) =>
                       List.map
                         (fn alternative =>
                           withLocals
                             ( unknownLocals alternative
                             , fn () =>
                                 ( alternative
                                 , Option.map desugarExpr guard
                                 , desugarExpr body
                                 )))
                         alternatives
                   | _ =>
                       [ withLocals
                           ( unknownLocals pattern
                           , fn () =>
                               ( pattern
                               , Option.map desugarExpr guard
                               , desugarExpr body
                               )) ])
               branches)
          , span
          )
    | Ast.EBorrow (mutable, ampersand, operand, span) =>
        Ast.EBorrow (mutable, ampersand, desugarExpr operand, span)
    | Ast.EFn (params, result, body, span) =>
        Ast.EFn
          ( params
          , result
          , withShape (TrySugar.shapeOf result, fn () => desugarExpr body)
          , span
          )
    | Ast.EExtern _ => expression

  and desugarBindings bindings body =
    case bindings of
      [] => desugarExpr body
    | binding :: rest =>
        let
          val extraLocals =
            case binding of
              Ast.BVal {name, annot, ...} => [(name, annotShape annot)]
            | Ast.BPat {pattern, ...} => unknownLocals pattern
            | Ast.BFun {name, ...} => [(name, NONE)]
            | Ast.BGuard {pattern = SOME pattern, ...} => unknownLocals pattern
            | Ast.BGuard {pattern = NONE, ...} => []
          val inner =
            withLocals (extraLocals, fn () => desugarBindings rest body)

          fun tryCase
                (successPattern, successBody, operand, trySpan, span, shape) =
            let
              val operandShape = protocolOperandShape (operandShape operand)
              val _ =
                case shape of
                  TrySugar.ModuleShape _ =>
                    (case operandShape of
                       OperandUnknown => reportUnknownOperand trySpan
                     | OperandResult => ()
                     | OperandOption => ())
                | _ => ()

              val protocolMissing =
                case shape of
                  TrySugar.ModuleShape path =>
                    (case operandShape of
                       OperandResult =>
                         let
                           val name = protocolName (path, "try_error")
                         in
                           if TryOracle.hasFunction (!tryOracle, name) then NONE
                           else SOME name
                         end
                     | OperandOption =>
                         let
                           val name = protocolName (path, "try_none")
                         in
                           if TryOracle.hasFunction (!tryOracle, name) then NONE
                           else SOME name
                         end
                     | OperandUnknown => NONE)
                | _ => NONE
              val _ =
                case protocolMissing of
                  SOME name => reportMissingProtocol (trySpan, name)
                | NONE => ()
              fun protocolCall suffix arguments =
                case shape of
                  TrySugar.ModuleShape path =>
                    Ast.ECall (protocolName (path, suffix), arguments, trySpan)
                | _ => raise Fail "desugar: protocol call outside module shape"
              fun failureOrProtocol suffix arguments =
                case protocolMissing of

                  SOME _ => Ast.EVar ("None", Diag.syntheticSpan trySpan)
                | NONE => protocolCall suffix arguments
              val (successPattern, failurePattern, failureValue) =
                case shape of
                  TrySugar.ResultShape =>
                    let
                      val errorName = freshTryName "__yack_try_err_"

                      val errorSpan = Diag.syntheticSpan trySpan
                      val errorVariable = Ast.EVar (errorName, errorSpan)
                      val errorPattern = Ast.PVar (errorName, errorSpan)
                    in
                      ( Ast.PConstructor ("Ok", SOME successPattern, trySpan)
                      , Ast.PConstructor ("Error", SOME errorPattern, trySpan)
                      , Ast.ECall ("Error", [errorVariable], trySpan)
                      )
                    end
                | TrySugar.OptionShape =>
                    ( Ast.PConstructor ("Some", SOME successPattern, trySpan)
                    , Ast.PConstructor ("None", NONE, trySpan)
                    , Ast.EVar ("None", trySpan)
                    )
                | TrySugar.ModuleShape _ =>
                    (case operandShape of
                       OperandResult =>
                         let
                           val errorName = freshTryName "__yack_try_err_"
                           val errorSpan = Diag.syntheticSpan trySpan
                           val errorVariable = Ast.EVar (errorName, errorSpan)
                           val errorPattern = Ast.PVar (errorName, errorSpan)
                         in
                           ( Ast.PConstructor ("Ok", SOME successPattern, trySpan)
                           , Ast.PConstructor ("Error", SOME errorPattern, trySpan)
                           , failureOrProtocol "try_error" [errorVariable]
                           )
                         end
                     | OperandOption =>
                         ( Ast.PConstructor ("Some", SOME successPattern, trySpan)
                         , Ast.PConstructor ("None", NONE, trySpan)
                         , failureOrProtocol "try_none" []
                         )
                     | OperandUnknown =>

                         let
                           val errorName = freshTryName "__yack_try_err_"
                           val errorSpan = Diag.syntheticSpan trySpan
                           val errorPattern = Ast.PVar (errorName, errorSpan)
                         in
                           ( Ast.PConstructor ("Ok", SOME successPattern, trySpan)
                           , Ast.PConstructor ("Error", SOME errorPattern, trySpan)
                           , protocolCall "try_error"
                               [Ast.EVar (errorName, errorSpan)]
                           )
                         end)
            in
              Ast.ECase
                ( desugarExpr operand
                , [ (successPattern, NONE, successBody)
                  , (failurePattern, NONE, failureValue)
                  ]
                , span
                )
            end
          fun tryBinding (shape, pattern, operand, trySpan, span) =
            ( trySites := (trySpan, shape, Propagate) :: !trySites
            ; tryCase (pattern, inner, operand, trySpan, span, shape)
            )
          fun tryElseCase
                (successPattern, successBody, operand, fallbackBinding,
                 fallback, trySpan, span) =
            let
              val shape =
                case fallbackBinding of

                  SOME _ => OperandResult
                | NONE =>
                    (case protocolOperandShape (operandShape operand) of
                       OperandResult => OperandResult
                     | OperandOption => OperandOption
                     | OperandUnknown =>
                         (reportUnknownOperand trySpan; OperandUnknown))
              val _ =
                trySites :=
                  ( trySpan
                  , case shape of
                      OperandResult => TrySugar.ResultShape
                    | OperandOption => TrySugar.OptionShape
                    | OperandUnknown => TrySugar.ResultShape
                  , Fallback
                  ) :: !trySites
              val errorSpan = Diag.syntheticSpan trySpan
              val failurePattern =
                case fallbackBinding of
                  SOME "_" => Ast.PWildcard errorSpan
                | SOME name => Ast.PVar (name, errorSpan)
                | NONE =>
                    Ast.PVar (freshTryName "__yack_try_err_", errorSpan)
              val (successPattern, failurePattern) =
                case shape of
                  OperandResult =>
                    ( Ast.PConstructor ("Ok", SOME successPattern, trySpan)
                    , Ast.PConstructor
                        ("Error", SOME failurePattern, trySpan)
                    )
                | OperandOption =>
                    ( Ast.PConstructor ("Some", SOME successPattern, trySpan)
                    , Ast.PConstructor ("None", NONE, trySpan)
                    )
                | OperandUnknown =>
                    ( Ast.PConstructor ("Ok", SOME successPattern, trySpan)
                    , Ast.PConstructor
                        ("Error", SOME failurePattern, trySpan)
                    )
              val fallbackValue = desugarExpr fallback
            in
              Ast.ECase
                ( desugarExpr operand
                , [ (successPattern, NONE, successBody)
                  , (failurePattern, NONE, fallbackValue)
                  ]
                , span
                )
            end
        in
          case binding of
            Ast.BVal
                { name, annot, value = Ast.ETry (operand, trySpan), span } =>
              (case !tryShape of
                 SOME shape =>
                   (case annot of
                      NONE =>
                        tryBinding
                          (shape, Ast.PVar (name, span), operand, trySpan, span)
                    | SOME ty =>
                        let
                          val valueName = freshTryName "__yack_try_val_"
                          val annotated =
                            Ast.ELet
                              ( [ Ast.BVal
                                    { name = name
                                    , annot = SOME ty
                                    , value =
                                        Ast.EVar
                                          (valueName, Diag.syntheticSpan trySpan)
                                    , span = span
                                    }
                                ]
                              , inner
                              , span
                              )
                        in
                          tryCase
                            ( Ast.PVar (valueName, trySpan)
                            , annotated
                            , operand
                            , trySpan
                            , span
                            , shape
                            )
                        end)
               | NONE =>
                   Ast.ELet
                     ( [ Ast.BVal
                           { name = name
                           , annot = annot
                           , value = desugarExpr operand
                           , span = span
                           }
                       ]
                     , inner
                     , span
                     ))
          | Ast.BVal
                { name, annot,
                  value = Ast.ETryElse (operand, (binding, fallback), trySpan),
                  span } =>
              (case annot of
                 NONE =>
                   tryElseCase
                     ( Ast.PVar (name, span), inner, operand, binding,
                       fallback, trySpan, span )
               | SOME ty =>
                   let
                     val valueName = freshTryName "__yack_try_val_"
                     val annotated =
                       Ast.ELet
                         ( [ Ast.BVal
                               { name = name
                               , annot = SOME ty
                               , value =
                                   Ast.EVar
                                     (valueName, Diag.syntheticSpan trySpan)
                               , span = span
                               }
                           ]
                         , inner
                         , span
                         )
                   in
                     tryElseCase
                       ( Ast.PVar (valueName, trySpan), annotated, operand,
                         binding, fallback, trySpan, span )
                   end)
          | Ast.BPat { pattern, value = Ast.ETry (operand, trySpan), span } =>
              (case !tryShape of
                 SOME shape =>
                   tryBinding (shape, pattern, operand, trySpan, span)
               | NONE =>
                   Ast.ECase
                     ( desugarExpr operand
                     , [ (pattern, NONE, inner) ]
                     , span
                     ))
          | Ast.BPat
                { pattern,
                  value = Ast.ETryElse (operand, (binding, fallback), trySpan),
                  span } =>
              tryElseCase
                (pattern, inner, operand, binding, fallback, trySpan, span)
          | Ast.BVal { name, annot, value, span } =>
              Ast.ELet
                ( [ Ast.BVal
                      { name = name
                      , annot = annot
                      , value = desugarExpr value
                      , span = span
                      }
                  ]
                , inner
                , span
                )
          | Ast.BPat { pattern, value, span } =>
              Ast.ECase
                ( desugarExpr value
                , [ (pattern, NONE, inner) ]
                , span
                )
          | Ast.BFun { name, nameSpan, params, result, body, span } =>
              Ast.ELet
                ( [ Ast.BFun
                      { name = name
                      , nameSpan = nameSpan
                      , params = params
                      , result = result
                      , body =
                          withFunction
                            (params, result, fn () => desugarExpr body)
                      , span = span
                      }
                  ]
                , inner
                , span
                )
          | Ast.BGuard { pattern = NONE, value, fallback, span } =>
              Ast.EIf
                ( desugarExpr value
                , inner
                , desugarExpr fallback
                , span
                )
          | Ast.BGuard { pattern = SOME pattern, value, fallback, span } =>
              Ast.ECase
                ( desugarExpr value
                , [ (pattern, NONE, inner)
                  , (Ast.PWildcard (Ast.patternSpan pattern),
                     NONE, desugarExpr fallback)
                  ]
                , span
                )
        end

  and desugarPipe (left, right, span) =
    case right of
      Ast.ECall (name, arguments, _) =>
        Ast.ECall (name, left :: arguments, span)
    | Ast.EVar (name, _) =>
        Ast.ECall (name, [left], span)
    | Ast.EField _ =>
        (case qualifiedName right of
           SOME name => Ast.ECall (name, [left], span)
         | NONE => Ast.EBin ("|>", left, right, span))
    | _ => Ast.EBin ("|>", left, right, span)

  and qualifiedName expression =
    case expression of
      Ast.EVar (name, _) => SOME name
    | Ast.EField (field, base, _) =>
        (case qualifiedName base of
           SOME name => SOME (name ^ "." ^ field)
         | NONE => NONE)
    | _ => NONE
end
