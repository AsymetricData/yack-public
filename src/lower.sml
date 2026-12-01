structure Lower =
struct

  val literalFits = LowerTypes.literalFits
  val literalText = LowerTypes.literalText

  type input = LowerCtx.input

  type traceSite = LowerCtx.traceSite

  type result =
    { program : Ir.program
    , diagnostics : Diag.t list
    , sites : traceSite list
    }

  val builtinSpan = { start = Pos.start, stop = Pos.start }

  fun lowerFrom roots
      (input as { program
       , functions
       , datatypes
       , expressionTypes
       , bindingTypes
       , calls
       , functionValues
       , applications
       , drops
       , partialDrops
       , earlyDrops
       , borrowedLambdaParams
       , mode
       } : input) =
    let
      val cx = LowerCtx.make input

      val _ = (#lowerExprRef cx) := SOME (LowerExpr.make cx)
      val stackMode = #stackMode cx
      val context = #context cx
      val diagnostics = #diagnostics cx
      val emitted = #emitted cx
      val dataDefinitions = #dataDefinitions cx
      val dataSeen = #dataSeen cx
      val queue = #queue cx
      val seen = #seen cx
      val reported = #reported cx
      val currentFunEnv = #currentFunEnv cx
      val currentBorrowed = #currentBorrowed cx
      val currentFunctionName = #currentFunctionName cx
      val traceCounter = #traceCounter cx
      val traceSites = #traceSites cx
      val externDeclarations = #externDeclarations cx
      val arenaDepth = #arenaDepth cx
      val tempCounter = #tempCounter cx
      val lambdaCounter = #lambdaCounter cx
      val expressionTypeTable = #expressionTypeTable cx
      val bindingTypeTable = #bindingTypeTable cx
      val callTable = #callTable cx
      val functionValueTable = #functionValueTable cx
      val applicationTable = #applicationTable cx
      val dropTable = #dropTable cx
      val partialDropTable = #partialDropTable cx

      fun report code message span notes hints =
        LowerReport.report cx code message span notes hints

      fun reportOnce key code message span notes hints =
        LowerReport.reportOnce cx key code message span notes hints

      fun lookupFunction name = LowerLookup.lookupFunction cx name

      fun lookupDeclaration name = LowerLookup.lookupDeclaration cx name

      fun instantiate substitution ty = LowerSpec.instantiate cx substitution ty

      fun makeParamDrop (name, span, ty) =
        LowerDrop.makeParamDrop cx (name, span, ty)

      val typeLowering = LowerTypes.make cx

      val typeSuffix = #typeSuffix typeLowering
      val lowerType = #lowerType typeLowering
      val typeAt = #typeAt typeLowering
      val bindingTypeAt = #bindingTypeAt typeLowering
      val earlyDropsAt = #earlyDropsAt typeLowering
      val sortFields = #sortFields typeLowering
      val findFieldIndex = #findFieldIndex typeLowering
      val sanitize = #sanitize typeLowering

      fun completeSubstitution sigInfo substitution =
        LowerSpec.completeSubstitution cx sigInfo substitution

      fun specializationNameWithValues name sigInfo substitution values =
        LowerSpec.specializationNameWithValues cx name sigInfo substitution values

      fun schedule (name, substitution, values) = LowerSpec.schedule cx (name, substitution, values)

      val patterns = LowerPattern.make cx
      val viewBinders = #viewBinders patterns
      val lowerPattern = #lowerPattern patterns

      fun lowerExpr substitution expression =
        LowerCtx.lowerExpr cx substitution expression

      fun lowerFunction (name, substitution, valueSubstitution) =
        case (lookupFunction name, lookupDeclaration name) of
          (SOME (_, sigInfo),
           SOME (Ast.DFun {params, body, span, recursive = declaredRec, ...})) =>
            if not (completeSubstitution sigInfo substitution) then
              ( reportOnce
                  ("function-specialization:" ^ name)
                  "E0601"
                  ("IR: cannot monomorphise function `" ^ name ^ "`")
                  span
                  ["substitution: " ^
                   String.concatWith ", "
                     (List.map
                        (fn (id, ty) =>
                          Int.toString id ^ "=" ^ Types.toString ty)
                        substitution)]
                  [];
                NONE )
            else
              let
                val parameterTypes =
                  List.map
                    (fn ty => instantiate substitution ty)
                    (#params sigInfo)
                val loweredParameterTypes =
                  List.map
                    (fn ty =>
                      case lowerType span ty of
                        SOME lowered => lowered
                      | NONE => Ir.Unit)
                    parameterTypes
                val parameters =
                  ListPair.zip
                    (List.map (fn param => #name param) params,
                     loweredParameterTypes)

                val borrowedParams =
                  List.mapPartial
                    (fn (index, _) =>
                      if index < List.length params then
                        SOME (#name (List.nth (params, index)))
                      else NONE)
                    valueSubstitution
                val functionDrops =
                  List.mapPartial
                    (fn (param, ty) =>
                       if List.exists
                            (fn name => name = #name param) borrowedParams
                       then NONE
                       else makeParamDrop (#name param, #span param, ty))
                    (ListPair.zip (params, loweredParameterTypes) handle _ => [])
                val result =
                  case lowerType span (instantiate substitution (#result sigInfo)) of
                    SOME lowered => lowered
                  | NONE => Ir.Unit
                val funEnv =
                  List.mapPartial
                    (fn (index, target) =>
                      if index < List.length params then
                        SOME (#name (List.nth (params, index)), target)
                      else NONE)
                    valueSubstitution
                val savedFunEnv = !currentFunEnv
                val _ = currentFunEnv := funEnv
                val savedBorrowed = !currentBorrowed
                val _ = currentBorrowed := borrowedParams
                val savedName = !currentFunctionName
                val _ = currentFunctionName := name
                val body' = lowerExpr substitution body
                val _ = currentFunctionName := savedName
                val _ = currentBorrowed := savedBorrowed
                val _ = currentFunEnv := savedFunEnv
                val loweredName =
                  specializationNameWithValues name sigInfo substitution
                    valueSubstitution
                val recursive =
                  declaredRec orelse Ir.callsName loweredName body'
              in
                SOME
                  { sourceName = name
                  , name = loweredName
                  , params = parameters
                  , result = result
                  , recursive = recursive
                  , body = body'
                  , drops = functionDrops
                  , borrowed = borrowedParams
                  }
              end
          | _ => NONE

      fun processQueue () =
        case !queue of
          [] => ()
        | (name, substitution, valueSubstitution) :: rest =>
            ( queue := rest
            ; case lowerFunction (name, substitution, valueSubstitution) of
                SOME definition =>
                  (emitted := definition :: !emitted; processQueue ())
              | NONE => processQueue ()
            )

      val _ =
        List.app
          (fn name =>
            case lookupFunction name of
              SOME (_, sigInfo) =>
                if name = "main" orelse completeSubstitution sigInfo [] then
                  schedule (name, [], [])
                else ()
            | NONE => ())
          roots
      val _ = processQueue ()
      val _ = LowerEscape.annotate (!emitted)
      val _ = LowerGuard.verifyRegions cx
      fun finishSite (site : traceSite) = LowerTrace.finishSite cx site
    in
      { program =
          { datatypes = List.rev (!dataDefinitions)
          , functions = List.rev (!emitted)
          , externs = List.rev (!externDeclarations)
          }
      , diagnostics = List.map Diag.demangle (List.rev (!diagnostics))
      , sites = List.map finishSite (List.rev (!traceSites))
      }
    end

  fun lower input = lowerFrom ["main"] input
end
