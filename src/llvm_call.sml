structure LlvmCall =
struct
  open LlvmTypes
  structure B = LlvmBuild

  fun dropValue (cx : LlvmCtx.t) (value, ty) =
    LlvmDrop.dropValue cx (value, ty)

  fun freeIfHeap (cx : LlvmCtx.t) value =
    LlvmDrop.freeIfHeap cx value

  fun lowerStringBuiltin (cx : LlvmCtx.t)
    (locals : localEntry list, name : string,
     arguments : (Ir.expr * bool) list, resultTy : Ir.ty,
     site : Ir.site ref) =
    LlvmBuiltinString.lower cx (locals, name, arguments, resultTy, !site)
  fun lowerSysBuiltin (cx : LlvmCtx.t)
    (locals : localEntry list, name : string, arguments : Ir.expr list,
     resultTy : Ir.ty) =
    LlvmBuiltinSys.lower cx (locals, name, arguments, resultTy)
  fun lowerBytesBuiltin (cx : LlvmCtx.t)
    (locals : localEntry list, name : string,
     arguments : (Ir.expr * bool) list, resultTy : Ir.ty,
     site : Ir.site ref) =
    LlvmBuiltinBytes.lower cx (locals, name, arguments, resultTy, !site)
  fun lowerArrayBuiltin (cx : LlvmCtx.t)
    (locals : localEntry list, name : string, arguments : Ir.expr list,
     resultTy : Ir.ty, siteRef : Ir.site ref) =
    LlvmBuiltinArray.lower cx
      (locals, name, arguments, resultTy, siteRef)
  fun lowerMapBuiltin (cx : LlvmCtx.t)
    (locals : localEntry list, name : string,
     arguments : (Ir.expr * bool) list, resultTy : Ir.ty,
     siteRef : Ir.site ref) =
    LlvmBuiltinMap.lower cx
      (locals, name, arguments, resultTy, siteRef)

  fun printfCall (cx : LlvmCtx.t, format : string, argument : value) =
    B.callVariadicDiscard (cx, "i32", "(ptr, ...)", "printf",
                           "ptr " ^ format ^ ", " ^ typed argument)

  fun handleOsExit (cx : LlvmCtx.t, _ : string, _ : Ir.ty,
                    lowered : value list) : value =
    let
      val argument =
        case lowered of
          [value] => LlvmValue.coerce cx (value, Ir.Int 32)
        | _ => { text = "0", ty = Ir.Int 32, const = true }
    in
      B.callVoid (cx, "exit", typed argument);
      { text = "", ty = Ir.Unit, const = true }
    end

  fun handlePrintInt (cx : LlvmCtx.t, _ : string, _ : Ir.ty,
                      lowered : value list) : value =
    let
      val argument =
        case lowered of
          [value] => LlvmValue.coerce cx (value, Ir.Int 32)
        | _ => { text = "0", ty = Ir.Int 32, const = true }
    in
      printfCall (cx, "@.fmt_int", argument);
      { text = "", ty = Ir.Unit, const = true }
    end

  fun handlePrintInt64 (cx : LlvmCtx.t, _ : string, _ : Ir.ty,
                        lowered : value list) : value =
    let
      val argument =
        case lowered of
          [value] => LlvmValue.coerce cx (value, Ir.Int 64)
        | _ => { text = "0", ty = Ir.Int 64, const = true }
    in
      printfCall (cx, "@.fmt_int64", argument);
      { text = "", ty = Ir.Unit, const = true }
    end

  fun handleInt64ToInt (cx : LlvmCtx.t, _ : string, _ : Ir.ty,
                        lowered : value list) : value =
    let
      val argument =
        case lowered of
          [value] => LlvmValue.coerce cx (value, Ir.Int 64)
        | _ => { text = "0", ty = Ir.Int 64, const = true }
    in
      { text = LlvmOp.checkedNarrow cx (#text argument)
      , ty = Ir.Int 32, const = false }
    end

  fun handleInt64ToIntWrapping (cx : LlvmCtx.t, _ : string, _ : Ir.ty,
                                lowered : value list) : value =
    let
      val argument =
        case lowered of
          [value] => LlvmValue.coerce cx (value, Ir.Int 64)
        | _ => { text = "0", ty = Ir.Int 64, const = true }
      val result =
        B.trunc (cx, "int64.to.int", "i64", #text argument, "i32")
    in
      { text = result, ty = Ir.Int 32, const = false }
    end

  fun handleInt64Wrapping (cx : LlvmCtx.t, name : string, _ : Ir.ty,
                           lowered : value list) : value =
    let
      val (left, right) =
        case lowered of
          [l, r] => (LlvmValue.coerce cx (l, Ir.Int 64), LlvmValue.coerce cx (r, Ir.Int 64))
        | _ => ( { text = "0", ty = Ir.Int 64, const = true }
               , { text = "0", ty = Ir.Int 64, const = true } )

      val result =
        if name = "int64_wrapping_add" then
          B.add (cx, "int64.wrap", "i64", #text left, #text right)
        else if name = "int64_wrapping_sub" then
          B.sub (cx, "int64.wrap", "i64", #text left, #text right)
        else
          B.mul (cx, "int64.wrap", "i64", #text left, #text right)
    in
      { text = result, ty = Ir.Int 64, const = false }
    end

  fun handleIntToInt64 (cx : LlvmCtx.t, _ : string, _ : Ir.ty,
                        lowered : value list) : value =
    let
      val argument =
        case lowered of
          [value] => LlvmValue.coerce cx (value, Ir.Int 32)
        | _ => { text = "0", ty = Ir.Int 32, const = true }
      val result =
        B.sext (cx, "int.to.int64", "i32", #text argument, "i64")
    in
      { text = result, ty = Ir.Int 64, const = false }
    end

  fun handlePrintFloat (cx : LlvmCtx.t, _ : string, _ : Ir.ty,
                        lowered : value list) : value =
    let
      val argument =
        case lowered of
          [value] => LlvmValue.coerce cx (value, Ir.Float 64)
        | _ => { text = "0.0", ty = Ir.Float 64, const = true }
    in
      printfCall (cx, "@.fmt_float", argument);
      { text = "", ty = Ir.Unit, const = true }
    end

  fun handlePrintBool (cx : LlvmCtx.t, _ : string, _ : Ir.ty,
                       lowered : value list) : value =
    let
      val argument =
        case lowered of
          [value] => LlvmValue.coerce cx (value, Ir.Int 32)
        | _ => { text = "0", ty = Ir.Int 32, const = true }
    in
      printfCall (cx, "@.fmt_int", argument);
      { text = "", ty = Ir.Unit, const = true }
    end

  fun handleNewToken (_ : LlvmCtx.t, _ : string, resultTy : Ir.ty,
                      _ : value list) : value =
    { text = "0", ty = resultTy, const = true }

  fun handleConsumeToken (_ : LlvmCtx.t, _ : string, _ : Ir.ty,
                          _ : value list) : value =
    { text = "", ty = Ir.Unit, const = true }

  fun handleArenaKeep (cx : LlvmCtx.t, _ : string, resultTy : Ir.ty,
                       lowered : value list) : value =
    (case lowered of
       [value] =>
         let
           val previous = !(#inPromotion cx)
           val previousRegion = !(#promotionRegion cx)
           val _ = (#promotionRegion cx) := !(#currentRegionArg cx)
           val _ = (#inPromotion cx) := true
           val promoted = LlvmRoot.rootValue cx (value, resultTy)
           val _ = (#inPromotion cx) := previous
           val _ = (#promotionRegion cx) := previousRegion
         in
           promoted
         end
     | _ => { text = "", ty = resultTy, const = true })

  fun exactly (names : string list) (name : string) =
    List.exists (fn candidate => candidate = name) names

  val specialCalls
    : ((string -> bool)
       * (LlvmCtx.t * string * Ir.ty * value list -> value)) list =
    [ (exactly ["os.exit"], handleOsExit)
    , (exactly ["print_int"], handlePrintInt)
    , (exactly ["print_int64"], handlePrintInt64)
    , (exactly ["int64_to_int"], handleInt64ToInt)
    , (exactly ["int64_to_int_wrapping"], handleInt64ToIntWrapping)
    , (exactly ["int64_wrapping_add", "int64_wrapping_sub",
                "int64_wrapping_mul"], handleInt64Wrapping)
    , (exactly ["int_to_int64"], handleIntToInt64)
    , (exactly ["print_float"], handlePrintFloat)
    , (exactly ["print_bool"], handlePrintBool)
    , (exactly ["new_token", "new_resource"], handleNewToken)
    , (exactly ["consume_token", "drop_resource"], handleConsumeToken)
    , (String.isPrefix "yack_arena_keep", handleArenaKeep)
    ]

  fun lowerCall (cx : LlvmCtx.t)
    (locals : localEntry list, name : string, arguments : Ir.expr list,
     resultTy : Ir.ty, escaping : bool ref) =
    let
      val lowered = List.map (LlvmCtx.lowerExpr cx locals) arguments
    in
      case List.find (fn (matches, _) => matches name) specialCalls of
        SOME (_, run) => run (cx, name, resultTy, lowered)
      | NONE =>
        let

          val destinations =
            case List.find (fn (candidate, _) => candidate = name)
                   (#functionParams cx) of
              SOME (_, params) => params
            | NONE =>
                raise Fail
                  ("llvm: call to unknown function `" ^ name ^ "`: the " ^
                   "definition table has no entry, so its `!`/`@` parameters " ^
                   "cannot be converted (internal compiler error)")
          val lowered =
            LlvmClosure.adaptArguments cx
              (fn index => LowerEscapeSummary.calleeKeeps (name, index))
              (lowered, destinations)
          val argumentsText =
            String.concatWith ", " (List.map typed lowered)
          val callArguments =
            if not (#stackMode cx) then argumentsText
            else
              let

                val regionArgument =
                  if StackPlan.regionUnused (#stackPlan cx) name then
                    "ptr poison"
                  else
                    "ptr " ^
                    B.allocaEntry (cx, "callregion", "%yack.region")
                val dest =

                  if (#stackMode cx) andalso not (List.null (!(#arenaMarks cx)))
                  then !(#currentRegionArg cx)
                  else if !escaping then !(#currentDestArg cx)

                  else if not (StackPlan.writesDest (#stackPlan cx) name)
                       andalso
                       not (StackPlan.recyclesCells (#stackPlan cx) name)
                  then !(#currentDestArg cx)
                  else !(#currentRegionArg cx)

                val _ = LlvmLocal.ensureRegionFor cx dest
              in
                LlvmClosure.callArguments
                  { stackMode = true
                  , region = regionArgument
                  , dest = "ptr " ^ dest
                  , block = NONE
                  , arguments = argumentsText
                  }
              end
        in
          if isUnit resultTy then
            ( B.callVoid (cx, name, callArguments)
            ; { text = "", ty = Ir.Unit, const = true }
            )
          else
            let val reg = B.call (cx, "call", llvmTy resultTy, name, callArguments) in
              { text = reg, ty = resultTy, const = false }
            end
        end
    end

end
