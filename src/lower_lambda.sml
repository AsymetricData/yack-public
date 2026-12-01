structure LowerLambda =
struct

  fun make (cx : LowerCtx.t) {typeAt, bindingTypeAt} =
    let
      val borrowedLambdaParams = #borrowedLambdaParams cx

      val emitted = #emitted cx

      val currentFunEnv = #currentFunEnv cx

      fun makeParamDrop (name, span, ty) = LowerDrop.makeParamDrop cx (name, span, ty)

      fun freshLambdaName span = LowerSpec.freshLambdaName cx span

      fun registerExtern (symbol, package, library, parameters, result, span) =
        LowerSpec.registerExtern cx
          (symbol, package, library, parameters, result, span)

      fun lowerExpr substitution expression = LowerCtx.lowerExpr cx substitution expression

      fun lowerFn substitution (params, body, span) =
            let
              val functionType = typeAt substitution span
              val result =
                case functionType of
                  Ir.TFun (_, resultType) => resultType
                | Ir.TClosure (_, _, resultType) => resultType
                | _ => Ir.Unit
              val parameters =
                List.map
                  (fn (param : Ast.param) =>
                    (#name param, bindingTypeAt substitution (#span param)))
                  params
              val name = freshLambdaName span
              val savedFunEnv = !currentFunEnv
              val _ = currentFunEnv := []
              val savedBorrowed = !(#currentBorrowed cx)
              val _ = (#currentBorrowed cx) := []
              val body' = lowerExpr substitution body
              val _ = (#currentBorrowed cx) := savedBorrowed
              val _ = currentFunEnv := savedFunEnv

              val functionDrops =
                List.mapPartial
                  (fn (param : Ast.param) =>
                    makeParamDrop
                      ( #name param
                      , #span param
                      , bindingTypeAt substitution (#span param) ))
                  params
              val borrowedNames =
                List.mapPartial
                  (fn (param : Ast.param) =>
                    if List.exists
                         (fn (span, name) =>
                           name = #name param andalso span = #span param)
                         borrowedLambdaParams
                    then SOME (#name param)
                    else NONE)
                  params
              val _ =
                emitted :=
                  { sourceName = name
                  , name = name
                  , params = parameters
                  , result = result
                  , recursive = false
                  , body = body'
                  , drops = functionDrops
                  , borrowed = borrowedNames
                  } :: !emitted
            in
              Ir.Closure (name, functionType)
            end

      fun lowerExtern substitution (symbol, library, params, span) =
            let
              val arguments =
                List.map
                  (fn (param : Ast.param) =>
                    Ir.Var
                      ( #name param
                      , bindingTypeAt substitution (#span param)
                      , NONE
                      ))
                  params
              val result = typeAt substitution span
              val parameterTypes = List.map (fn Ir.Var (_, ty, _) => ty
                                               | _ => Ir.Unit) arguments
              val package =
                LowerSpec.packageOfFunction (!(#currentFunctionName cx))
              val _ =
                registerExtern
                  (symbol, package, library, parameterTypes, result, span)
            in
              Ir.SysBuiltin ("extern:" ^ symbol, arguments, result)
            end

    in
      {lowerFn = lowerFn, lowerExtern = lowerExtern}
    end
end
