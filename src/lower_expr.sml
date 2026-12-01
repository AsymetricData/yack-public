structure LowerExpr =
struct
  fun make (cx : LowerCtx.t) =
    let
      val literalFits = LowerTypes.literalFits
      val literalText = LowerTypes.literalText
      val borrowedLambdaParams = #borrowedLambdaParams cx
      val emitted = #emitted cx

      val currentFunEnv = #currentFunEnv cx

      val arenaDepth = #arenaDepth cx

      fun reportOnce key code message span notes hints =
        LowerReport.reportOnce cx key code message span notes hints

      fun traced kind span expression = LowerTrace.traced cx kind span expression

      fun lookupFunction name = LowerLookup.lookupFunction cx name

      fun lookupConstructor name = LowerLookup.lookupConstructor cx name

      fun lookupFunctionValue span = LowerLookup.lookupFunctionValue cx span

      fun makeDrop (name, span, ty) = LowerDrop.makeDrop cx (name, span, ty)

      fun patternVariables pattern = LowerDrop.patternVariables pattern

      val typeLowering = LowerTypes.make cx

      val lowerType = #lowerType typeLowering

      val typeAt = #typeAt typeLowering

      val bindingTypeAt = #bindingTypeAt typeLowering

      val earlyDropsAt = #earlyDropsAt typeLowering
      val currentBorrowed = #currentBorrowed cx

      fun earlyDropsKeepingOwned (substitution, span) =
        List.filter
          (fn {name, ...} =>
            not (List.exists (fn candidate => candidate = name)
                   (!currentBorrowed)))
          (earlyDropsAt substitution span)

      val findFieldIndex = #findFieldIndex typeLowering

      fun specializationName name sigInfo substitution =
        LowerSpec.specializationName cx name sigInfo substitution

      fun schedule (name, substitution, values) = LowerSpec.schedule cx (name, substitution, values)

      fun lookupFunEnv name = LowerLookup.lookupFunEnv cx name

      val patterns = LowerPattern.make cx

      val viewBinders = #viewBinders patterns

      val lowerPattern = #lowerPattern patterns

      val lowerSprintf = LowerSprintf.make cx

      fun ctorSite ty =
        case ty of
          Ir.TData (_, _, true) => ref (Ir.Base Ir.Current)
        | _ => ref (Ir.Base Ir.NativeStack)

      fun copyIfNeeded ty value =
        case ty of
          Ir.TData (_, _, true) => Ir.Copy (value, ty)
        | _ => value

      fun argumentIsBorrow substitution argument =
        case typeAt substitution (Ast.exprSpan argument) of
          Ir.TBorrow _ => true
        | _ => false

      fun argumentIsConsumed substitution argument =
        not (argumentIsBorrow substitution argument) andalso
        (case argument of
           Ast.EVar _ => false
         | Ast.EBorrow _ => false
         | _ => true)

      val calls =
        LowerCall.make cx
          {typeAt = typeAt, lowerType = lowerType,
           copyIfNeeded = copyIfNeeded,
           argumentIsConsumed = argumentIsConsumed, ctorSite = ctorSite,
           lowerSprintf = lowerSprintf}

      val fieldLowering = LowerField.make cx {typeAt = typeAt}

      val lambdas =
        LowerLambda.make cx {typeAt = typeAt, bindingTypeAt = bindingTypeAt}

      fun lowerExpr substitution expression = LowerCtx.lowerExpr cx substitution expression

      fun lowerVar substitution (name, span) =
            (

              if #stackMode cx andalso
                 String.isSuffix ".thread.spawn" name
              then
                reportOnce
                  ("thread-spawn-value:" ^ Pos.toString (#start span))
                  "E0525"
                  ("`thread.spawn` cannot be used as a value in stack mode")
                  span
                  [ "a body passed through an aliased `spawn` would be built on this thread's stack, which the new thread does not own" ]
                  [ "call `thread.spawn (body)` directly"
                  , "or build with `--memory=heap`"
                  ]
              else () ;
            case lookupConstructor name of
               SOME (_, _, NONE) =>
                 let val resultType = typeAt substitution span in
                   Ir.Ctor
                     ( (case resultType of
                          Ir.TData (specialised, _, _) => specialised
                        | _ => "yack_data_unknown")
                     , name
                     , NONE
                     , resultType
                     , ctorSite resultType
                     )
                 end
             | SOME (_, _, SOME _) =>
                 ( reportOnce
                     ("ctor-value:" ^ name)
                     "E0608"
                     ("IR: constructor `" ^ name ^ "` expects an argument")
                     span
                     []
                     [];
                   Ir.UnitLit )
             | NONE =>
                 (case lookupFunEnv name of
                    SOME target =>
                      Ir.ClosureRef (target, typeAt substitution span)
                  | NONE =>
                 (case lookupFunctionValue span of
                    SOME {name = functionName, substitution = valueSubstitution, ...} =>
                      (case lookupFunction functionName of
                         NONE =>
                           ( reportOnce
                               ("function-value-target:" ^ functionName)
                               "E0604"
                               ("IR: unknown function value `" ^ functionName ^ "`")
                               span
                               []
                               []
                           ; Ir.UnitLit )
                       | SOME (_, sigInfo) =>
                           let
                             val target =
                               specializationName
                                 functionName sigInfo valueSubstitution
                             val _ = schedule (functionName, valueSubstitution, [])
                           in
                             Ir.ClosureRef (target, typeAt substitution span)
                           end)
                  | NONE =>
                      let
                        val ty = typeAt substitution span
                      in
                        copyIfNeeded ty (Ir.Var (name, ty, SOME span))
                      end)))

      fun lowerLet substitution (bindings, body) =
            let
              val loweredBindings =
                List.map
                  (fn binding =>
                    case binding of
                      Ast.BVal {name, value, span, ...} =>
                        ( name
                        , bindingTypeAt substitution span
                        , lowerExpr substitution value
                        )
                    | Ast.BPat {span, ...} =>
                        ( reportOnce
                            "ir-destructuring-binding"
                            "E0601"
                            "IR: internal error: destructuring binding survived desugaring"
                            span
                            []
                            []
                        ; ("", Ir.Unit, Ir.UnitLit)
                        )
                    | Ast.BFun _ =>
                        raise Fail "lower: desugared local function"
                    | Ast.BGuard _ =>
                        raise Fail "lower: desugared guard binding")
                  bindings
              val loweredDrops =
                List.mapPartial
                  (fn binding =>
                    case binding of
                      Ast.BVal {name, span, ...} =>
                        makeDrop (name, span, bindingTypeAt substitution span)
                    | Ast.BPat _ => NONE
                    | Ast.BFun _ =>
                        raise Fail "lower: desugared local function"
                    | Ast.BGuard _ =>
                        raise Fail "lower: desugared guard binding")
                  bindings
            in
              Ir.Let
                (loweredBindings, lowerExpr substitution body, loweredDrops)
            end

      fun lowerCase substitution (scrutinee, branches, span) =
            let
              val scrutineeType =
                typeAt substitution (Ast.exprSpan scrutinee)

              val owning =
                not (Ssa.isBorrow scrutineeType) andalso
                not (Ssa.isCopy scrutineeType)

              val dataConstructors =
                case scrutineeType of
                  Ir.TData (name, _, _) =>
                    (case LowerLookup.lookupDataDefinition cx name of
                       SOME definition => SOME (#constructors definition)
                     | NONE => NONE)
                | _ => NONE
              fun irrefutable pattern =
                case pattern of
                  Ast.PWildcard _ => true
                | Ast.PVar _ => true
                | Ast.PTuple (patterns, _) => List.all irrefutable patterns
                | Ast.PRecord (fields, _) =>
                    List.all (irrefutable o #2) fields
                | _ => false
              fun payloadHoldsLinear payload =
                case payload of
                  NONE => false
                | SOME ty =>
                    not (null (Ir.linearPaths (LowerDrop.isLinearData cx)
                                 (ty, [])))
              fun remainingBefore index =
                case dataConstructors of
                  NONE => NONE
                | SOME constructors =>
                    SOME
                      (List.foldl
                         (fn ((pattern, guard, _), kept) =>
                           case (pattern, guard) of
                             (Ast.PConstructor (name, argument, _), NONE) =>
                               if (case argument of
                                     NONE => true
                                   | SOME inner => irrefutable inner)
                               then List.filter
                                      (fn (candidate, _) => candidate <> name)
                                      kept
                               else kept
                           | _ => kept)
                         constructors
                         (List.take (branches, index)))
              fun topWildcardReleasesOnly (index, pattern) =
                case (pattern, remainingBefore index) of
                  (Ast.PWildcard _, SOME remaining) =>
                    List.all
                      (fn (_, payload) => not (payloadHoldsLinear payload))
                      remaining
                | _ => false
              fun branchAt index =
                let
                  val (pattern, guard, body) = List.nth (branches, index)

                  val drops =
                    owning andalso
                    (case pattern of
                       Ast.PWildcard _ => not (topWildcardReleasesOnly
                                                 (index, pattern))
                     | _ => true)
                  val views = viewBinders (pattern, scrutineeType, false)
                  fun isView span = List.exists (fn v => v = span) views
                in
                    ( lowerPattern substitution drops scrutineeType pattern
                    , Option.map (lowerExpr substitution) guard
                    , lowerExpr substitution body
                    , List.mapPartial
                        (fn (name, variableSpan) =>
                          if isView variableSpan then NONE
                          else
                          makeDrop
                            (name, variableSpan,
                             bindingTypeAt substitution variableSpan))
                        (patternVariables pattern)
                      @ earlyDropsKeepingOwned
                          (substitution, Ast.exprSpan body)
                    )
                end
              val loweredBranches =
                List.tabulate (List.length branches, branchAt)
            in
              Ir.Match
                (lowerExpr substitution scrutinee, loweredBranches,
                 typeAt substitution span)
            end

      fun lowerNode substitution expression =
        case expression of
          Ast.EInt (value, span) =>
            (case typeAt substitution span of
               Ir.Int width =>
                 if literalFits width value then Ir.IntLit (value, Ir.Int width)
                 else
                   ( reportOnce
                       ("int-literal:" ^ Pos.toString (#start span))
                       "E2002"
                       ("integer literal " ^ Int64.toString value ^
                        " does not fit in " ^ Int.toString width ^ " bits")
                       span [] [];
                     Ir.IntLit (Int64.fromInt 0, Ir.Int width) )
             | Ir.Float width =>
                 Ir.FloatLit
                   (Real.fromLargeInt (Int64.toLarge value), Ir.Float width)
             | _ =>
                 ( reportOnce
                     ("int-literal:" ^ Pos.toString (#start span))
                     "E0606"
                     "IR: integer literal does not have a numeric type"
                     span
                     []
                     [];
                   Ir.IntLit (value, Ir.Int 32) ))

        | Ast.ENat (name, span) =>
            let
              val functionName = !(#currentFunctionName cx)
              val key = "#" ^ name
              fun unresolved () =
                raise Fail
                  ("lower: natural `#" ^ name ^ "` has no value in `" ^
                   functionName ^ "`")
              val id =
                case lookupFunction functionName of
                  NONE => unresolved ()
                | SOME (_, sigInfo) =>
                    (case List.find (fn (candidate, _) => candidate = key)
                            (#typeVars sigInfo) of
                       SOME (_, ty) =>
                         (case Types.prune ty of
                            Types.TNatVar (id, _) => id
                          | _ => unresolved ())
                     | NONE => unresolved ())
              val value =
                case List.find (fn (candidate, _) => candidate = id)
                       substitution of
                  SOME (_, Types.TNat value) => value
                | _ => unresolved ()
            in
              Ir.IntLit (Int64.fromInt value, Ir.Int 32)
            end

        | Ast.EString (value, span) =>
            Ir.StringLit (value, typeAt substitution span)

        | Ast.EFloat (value, span) =>
            (case typeAt substitution span of
               Ir.Float width => Ir.FloatLit (value, Ir.Float width)
             | _ =>
                 ( reportOnce
                     ("float-literal:" ^ Pos.toString (#start span))
                     "E0606"
                     "IR: float literal does not have a float type"
                     span
                     []
                     [];
                   Ir.FloatLit (value, Ir.Float 64) ))

        | Ast.EBool (value, _) => Ir.BoolLit value

        | Ast.EUnit _ => Ir.UnitLit

        | Ast.EVar (name, span) =>
            lowerVar substitution (name, span)

        | Ast.EBin (operator, left, right, span) =>
            let
              fun isStringType ty =
                case ty of
                  Ir.TString => true
                | Ir.TBorrow (inner, _) => isStringType inner
                | _ => false

              fun fromEqualityVar argument =
                case LowerLookup.lookupExpressionType cx
                       (Ast.exprSpan argument) of
                  SOME ty =>
                    (case Types.prune ty of Types.TEqVar _ => true | _ => false)
                | NONE => false

              val comparing =
                (operator = "=" orelse operator = "<>" orelse
                 operator = "<" orelse operator = "<=" orelse
                 operator = ">" orelse operator = ">=") andalso
                isStringType (typeAt substitution (Ast.exprSpan left)) andalso
                isStringType (typeAt substitution (Ast.exprSpan right))
              val expression =
                if comparing then
                  let

                    val site = ref (Ir.Base Ir.Current)
                    fun operand argument =
                      ( lowerExpr substitution argument
                      , fromEqualityVar argument orelse
                        argumentIsConsumed substitution argument
                      )
                    val arguments = [operand left, operand right]
                    fun stringBuiltin name resultTy =
                      Ir.StringBuiltin (name, arguments, resultTy, site)
                  in
                    case operator of
                      "=" => stringBuiltin "string_eq" Ir.Bool
                    | "<>" =>
                        Ir.If (stringBuiltin "string_eq" Ir.Bool,
                               Ir.BoolLit false, Ir.BoolLit true, Ir.Bool)
                    | _ =>
                        let
                          val order = stringBuiltin "string_compare" (Ir.Int 32)
                          val zero = Ir.IntLit (0, Ir.Int 32)
                        in
                          Ir.Bin (operator, order, zero, Ir.Bool, site)
                        end
                  end
                else
                  Ir.Bin
                    ( operator
                    , lowerExpr substitution left
                    , lowerExpr substitution right
                    , typeAt substitution span
                    , ref (Ir.Base Ir.Current)
                    )
            in
              if operator = "^" then traced "string concat" span expression
              else expression
            end

        | Ast.ENeg (Ast.EInt (value, _), span) =>
            let val negated = Int64.~ value
            in
              case typeAt substitution span of
                Ir.Int width =>
                  if literalFits width negated then
                    Ir.IntLit (negated, Ir.Int width)
                  else
                    ( reportOnce
                        ("int-literal:" ^ Pos.toString (#start span))
                        "E2002"
                        ("integer literal " ^ literalText negated ^
                         " does not fit in " ^ Int.toString width ^ " bits")
                        span [] [];
                      Ir.IntLit (Int64.fromInt 0, Ir.Int width) )
              | ty =>
                  Ir.Neg
                    ( lowerExpr substitution (Ast.EInt (value, span))
                    , ty )
            end

        | Ast.ENeg (operand, span) =>
            Ir.Neg (lowerExpr substitution operand, typeAt substitution span)

        | Ast.ETry _ => raise Fail "desugared"
        | Ast.ETryElse _ => raise Fail "desugared"
        | Ast.EExt _ => raise Fail "unexpanded extension"
        | Ast.EInterp _ => raise Fail "desugared"

        | Ast.EIf (condition, thenBranch, elseBranch, span) =>
            let
              fun wrap branch expression =
                let
                  val drops =
                    earlyDropsKeepingOwned
                      (substitution, Ast.exprSpan branch)
                  val lowered = lowerExpr substitution expression
                in
                  if List.null drops then lowered
                  else Ir.Let ([], lowered, drops)
                end
            in
              Ir.If
                ( lowerExpr substitution condition
                , wrap thenBranch thenBranch
                , wrap elseBranch elseBranch
                , typeAt substitution span
                )
            end

        | Ast.ELet (bindings, body, _) =>
            lowerLet substitution (bindings, body)

        | Ast.ETuple (values, span) =>
            Ir.Tuple
              (List.map (lowerExpr substitution) values,
               typeAt substitution span)

        | Ast.ERecordUpdate _ =>
            raise Fail "internal: ERecordUpdate after expansion"

        | Ast.ERecord (fields, span) =>
            let
              val recordType = typeAt substitution span
            in
              case recordType of
                Ir.TRecord (declaredFields, _) =>
                  Ir.Record
                    (List.map
                       (fn (name, ty) =>
                         ( name
                         , case List.find
                                 (fn (candidate, _) => candidate = name)
                                 fields of
                             SOME (_, value) => lowerExpr substitution value
                           | NONE => Ir.UnitLit
                         ))
                       declaredFields,
                     recordType)
              | _ => Ir.Record ([], Ir.TRecord ([], Ir.DAffine))
            end

        | Ast.EField (field, base, span) =>
            (#lowerField fieldLowering) substitution (field, base, span)

        | Ast.ETupleIndex (index, base, span) =>
            Ir.TupleIndex
              (lowerExpr substitution base, index,
               typeAt substitution span)

        | Ast.ECall (name, arguments, span) =>
            (#lowerCall calls) substitution (name, arguments, span)

        | Ast.ECase (scrutinee, branches, span) =>
            lowerCase substitution (scrutinee, branches, span)

        | Ast.EFn (params, _, body, span) =>
            (#lowerFn lambdas) substitution (params, body, span)

        | Ast.EClosure {lam, captures, span, ...} =>
            if !arenaDepth > 0 then

              ( reportOnce
                  ("closure-arena:" ^ Pos.toString (#start span))
                  "E0524"
                  "capturing closure created inside an `arena` block"
                  span
                  [ "the block would outlive the arena's memory" ]
                  [ "create the closure before the `arena` block" ]
              ; Ir.UnitLit )
            else
            let

              val callInfo = LowerLookup.lookupCall cx span
              val (concreteSubstitution, emittedName) =
                case (lookupFunction lam, callInfo) of
                  (SOME (_, sigInfo), SOME info) =>
                    let
                      val concrete =
                        LowerSpec.deriveCallSubstitution
                          cx substitution sigInfo info
                    in
                      (concrete, specializationName lam sigInfo concrete)
                    end
                | (SOME (_, sigInfo), NONE) =>
                    ([], specializationName lam sigInfo [])
                | _ => ([], lam)
              val _ = schedule (lam, concreteSubstitution, [])
            in
            Ir.MakeClosure
              { lam = emittedName
              , captures =
                  List.map
                    (fn (name, useSpan) =>
                      lowerExpr substitution (Ast.EVar (name, useSpan)))
                    captures
              , ty = typeAt substitution span
              }
            end

        | Ast.EExtern {symbol, library, params, span, ...} =>
            (#lowerExtern lambdas) substitution (symbol, library, params, span)

        | Ast.EBorrow (mutable, _, operand, span) =>
            Ir.Borrow
              (mutable, lowerExpr substitution operand, typeAt substitution span)

        | Ast.EArena _ =>
            raise Fail "lower: desugared arena expression"
    in
      lowerNode
    end
end
