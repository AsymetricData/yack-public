structure LlvmExpr =
struct
  open LlvmTypes
  structure B = LlvmBuild

  fun lowerBin (cx : LlvmCtx.t) (operator, left, right, resultTy) =
    LlvmOp.lowerBin cx (operator, left, right, resultTy)

  fun dropValueSkipping (cx : LlvmCtx.t) (value, ty, skip) =
    LlvmDrop.dropValueSkipping cx (value, ty, skip)

  fun freeIfHeap (cx : LlvmCtx.t) value =
    LlvmDrop.freeIfHeap cx value

  fun closureValue (cx : LlvmCtx.t) (name, ty) =
    case ty of
      Ir.TClosure _ =>
        ( LlvmClosure.register (cx, name, ty)
        ; { text = LlvmClosure.blockRef name, ty = ty, const = true }
        )
    | _ => { text = "@" ^ name, ty = ty, const = true }

  fun lowerExpr (cx : LlvmCtx.t) (locals : localEntry list)
      (expression : Ir.expr) =
    let
      val value = lowerExprRaw cx locals expression
    in

      if (not (#stackMode cx)) andalso !(#storeRoot cx) then
        LlvmRoot.rootValue cx (value, #ty value)
      else
        value
    end

  and lowerExprRaw (cx : LlvmCtx.t) (locals : localEntry list)
      (expression : Ir.expr) =
    case expression of
      Ir.Reset (_, body) => lowerExprRaw cx locals body
    | Ir.Release (key, body) =>
        let
          val _ =
            case List.find (fn (name, _) => name = key) (!(#reuseTokens cx)) of
              SOME (_, token) => freeIfHeap cx token
            | NONE => ()
        in
          lowerExprRaw cx locals body
        end
    | Ir.IntLit (value, ty) =>
        { text = LlvmEmit.intText value, ty = ty, const = true }
    | Ir.FloatLit (value, ty) =>
        { text = floatText value, ty = ty, const = true }
    | Ir.StringLit (text, ty) =>
        let
          val name = LlvmEmit.registerString cx text
          val length = String.size text
          val v2 = Str.make (cx, "@" ^ name, Int.toString length, "false")
        in
          { text = v2, ty = ty, const = false }
        end
    | Ir.StringBuiltin (name, arguments, resultTy, site) =>
        LlvmCall.lowerStringBuiltin cx (locals, name, arguments, resultTy, site)
    | Ir.BytesBuiltin (name, arguments, resultTy, site) =>
        LlvmCall.lowerBytesBuiltin cx (locals, name, arguments, resultTy, site)
    | Ir.SysBuiltin (name, arguments, resultTy) =>
        LlvmCall.lowerSysBuiltin cx (locals, name, arguments, resultTy)
    | Ir.ArrayBuiltin (name, arguments, resultTy, siteRef) =>
        LlvmCall.lowerArrayBuiltin cx (locals, name, arguments, resultTy, siteRef)
    | Ir.MapBuiltin (name, arguments, resultTy, siteRef) =>
        LlvmCall.lowerMapBuiltin cx (locals, name, arguments, resultTy, siteRef)
    | Ir.PrintString (argument, consume) =>
        let
          val value = lowerExpr cx locals argument
          val owned = LlvmEmit.fresh cx "strowned"
          val freeLabel = LlvmEmit.freshLabel cx "print.strfree"
          val doneLabel = LlvmEmit.freshLabel cx "print.strdone"
          val data = Str.data (cx, #text value)
          val length = Str.length (cx, #text value)
          val length32 = B.trunc (cx, "strlen32", "i64", length, "i32")
          val _ =
            B.callVariadicDiscard (cx, "i32", "(ptr, ...)", "printf",
                                   "ptr @.fmt_string, i32 " ^ length32 ^
                                   ", ptr " ^ data)
          val _ =
            if consume then
              Str.drop (cx, #text value)
            else ()
        in
          { text = "", ty = Ir.Unit, const = true }
        end
    | Ir.BoolLit value =>
        { text = if value then "true" else "false"
        , ty = Ir.Bool
        , const = true
        }
    | Ir.UnitLit => { text = "", ty = Ir.Unit, const = true }
    | Ir.Var (name, ty, _) =>
        (case LlvmLocal.findLocal cx locals name of
           SOME value => value
         | NONE =>
             { text = if isUnit ty then "" else "0"
             , ty = ty
             , const = true
             })
    | Ir.Bin ("^", _, _, resultTy, site) =>
        let
          fun flatten expression =
            case expression of
              Ir.Bin ("^", left, right, _, _) =>
                flatten left @ flatten right
            | _ => [expression]
        in
          LlvmConcat.lowerConcat cx (locals, flatten expression, resultTy, site)
        end
    | Ir.Bin (operator, left, right, resultTy, _) =>
        lowerBin cx
          (operator, lowerExpr cx locals left, lowerExpr cx locals right, resultTy)
    | Ir.Neg (operand, resultTy) =>
        let val value = lowerExpr cx locals operand in
          case resultTy of
            Ir.Int _ =>
              { text = LlvmOp.lowerIntNeg cx
                  (LlvmValue.coerce cx (value, resultTy))
              , ty = resultTy
              , const = false
              }
          | Ir.Float _ =>
              let
                val reg =
                  B.fneg (cx, "neg", llvmTy resultTy,
                          #text (LlvmValue.coerce cx (value, resultTy)))
              in
                { text = reg, ty = resultTy, const = false }
              end
          | _ => value
        end
    | Ir.Call (name, arguments, resultTy, escaping) =>
        LlvmCall.lowerCall cx (locals, name, arguments, resultTy, escaping)
    | Ir.If (condition, thenBranch, elseBranch, resultTy) =>
        let
          val conditionValue = LlvmValue.coerce cx (lowerExpr cx locals condition, Ir.Bool)
          val thenLabel = LlvmEmit.freshLabel cx "if.then"
          val elseLabel = LlvmEmit.freshLabel cx "if.else"
          val joinLabel = LlvmEmit.freshLabel cx "if.join"
          val slot =
            if isUnit resultTy then NONE else SOME (LlvmLocal.allocStack cx resultTy)
          val _ =
            B.condBr (cx, #text conditionValue, thenLabel, elseLabel)
          val _ = B.label (cx, thenLabel)
          val thenValue = lowerExpr cx locals thenBranch
          val _ =
            case slot of
              NONE => ()
            | SOME destination =>
                B.store (cx, storageTy resultTy,
                         #text (LlvmValue.coerce cx (thenValue, resultTy)),
                         destination)
          val _ = B.br (cx, joinLabel)
          val _ = B.label (cx, elseLabel)
          val elseValue = lowerExpr cx locals elseBranch
          val _ =
            case slot of
              NONE => ()
            | SOME destination =>
                B.store (cx, storageTy resultTy,
                         #text (LlvmValue.coerce cx (elseValue, resultTy)),
                         destination)
          val _ = B.br (cx, joinLabel)
          val _ = B.label (cx, joinLabel)
        in
          case slot of
            NONE => { text = "", ty = Ir.Unit, const = true }
          | SOME source =>
              let val reg = B.load (cx, "if", llvmTy resultTy, source) in
                { text = reg, ty = resultTy, const = false }
              end
        end
    | Ir.Let (bindings, body, drops) =>
        let
          val useMark = LlvmLocal.letMarkNeeded cx bindings body
          val markSlot = if useMark then SOME (LlvmLocal.allocStack cx (Ir.Int 64)) else NONE
          val savedSlot = if useMark then SOME (B.allocaEntry (cx, "let.saved", "ptr")) else NONE
          val savedLargeSlot =
            if useMark then SOME (B.allocaEntry (cx, "let.saved.large", "ptr"))
            else NONE
          val _ =
            case (markSlot, savedSlot, savedLargeSlot) of
              (SOME slot, SOME saved, SOME savedLarge) =>
                let
                  val mark =
                    B.call (cx, "let.mark", "i64", "yack_region_mark",
                            "ptr %region, ptr " ^ saved ^ ", ptr " ^
                            savedLarge)
                in
                  B.store (cx, "i64", mark, slot)
                end
            | _ => ()
          fun bindOne ((name, _, valueExpr), locals) =
            LlvmLocal.bindLocal cx locals name (lowerExpr cx locals valueExpr)
          val extended = List.foldl bindOne locals bindings
          val value = lowerExpr cx extended body
          val _ =
            List.app
              (fn {name, ty, skip, ...} =>
                case LlvmLocal.findLocal cx extended name of
                  SOME bound => dropValueSkipping cx (bound, ty, skip)
                | NONE => ())
              drops
          val _ =
            case (markSlot, savedSlot, savedLargeSlot) of
              (SOME slot, SOME saved, SOME savedLarge) =>
                let
                  val mark = B.load (cx, "let.mark", "i64", slot)
                in
                  B.callVoid (cx, "yack_region_release",
                              "ptr %region, i64 " ^ mark ^ ", ptr " ^ saved ^
                              ", ptr " ^ savedLarge)
                end
            | _ => ()
        in
          value
        end
    | Ir.Tuple (values, ty) =>
        LlvmValue.lowerTuple cx (List.map (lowerExpr cx locals) values, ty)
    | Ir.Record (fields, ty) =>
        LlvmValue.lowerRecord cx
          (List.map (fn (name, value) => (name, lowerExpr cx locals value)) fields,
           ty)
    | Ir.Field (base, index, ty) =>
        let val value = lowerExpr cx locals base in
          case #ty value of
            Ir.TRecord (fields, _) =>
              let
                val fieldTy =
                  #2 ((List.nth (fields, index) handle _ => ("?", ty)))
                val reg =
                  LlvmValue.readAggregateField
                    (cx, "field", value, index, fieldTy)
                in
                { text = reg, ty = fieldTy, const = false }
              end
          | Ir.TBorrow (Ir.TRecord (fields, _), _) =>
              let
                val fieldTy =
                  #2 ((List.nth (fields, index) handle _ => ("?", ty)))
                val reg =
                  LlvmValue.readAggregateField
                    (cx, "borrow.field", value, index, fieldTy)
              in
                { text = reg, ty = fieldTy, const = false }
              end
          | _ => value
        end
    | Ir.RawField (base, offset, ty) =>
        let
          val value = lowerExpr cx locals base
          val pointer =
            B.getelementptr (cx, "raw.fieldp", "i8", #text value,
                             [("i64", Int.toString offset)])
          val reg = B.loadAligned (cx, "raw.field", llvmTy ty, pointer, "1")
        in
          { text = reg, ty = ty, const = false }
        end
    | Ir.TupleIndex (base, index, ty) =>
        let val value = lowerExpr cx locals base in
          let
            val reg =
              LlvmValue.readAggregateField (cx, "field", value, index, ty)
          in
            { text = reg, ty = ty, const = false }
          end
        end
    | Ir.Ctor (dataName, constructor, argument, resultTy, siteRef) =>
        LlvmCtor.lowerCtor cx
          ( dataName
          , constructor
          , Option.map (lowerExpr cx locals) argument
          , resultTy
          , siteRef
          )
    | Ir.Match (scrutinee, branches, resultTy) =>
        LlvmMatch.lowerMatch cx (locals, scrutinee, branches, resultTy)
    | Ir.Copy (operand, ty) =>
        LlvmValue.copyValue cx (lowerExpr cx locals operand, ty)
    | Ir.Borrow (_, operand, resultTy) =>
        let
          fun fallback () =
            let
              val value = lowerExpr cx locals operand
              fun spill () =
                let
                  val slot = LlvmLocal.allocStack cx (#ty value)
                  val _ =
                    B.store (cx, storageTy (#ty value),
                             (if isUnit (#ty value) then "0"
                              else #text value),
                             slot)
                in
                  { text = slot, ty = resultTy, const = false }
                end
              val borrowedValue =
                case #ty value of Ir.TBorrow _ => true | _ => false
            in
              case resultTy of
                Ir.TString => value
              | Ir.TBorrow (Ir.TString, _) => value
              | Ir.TBorrow (Ir.TData (n, _, _), _) =>
                  if InlineData.isInline n andalso not borrowedValue
                  then spill () else value
              | Ir.TBorrow (Ir.TArray _, _) => value
              | Ir.TBorrow (Ir.TMap _, _) => value
              | _ => spill ()
            end
          fun descend (pointer, currentTy, []) = (pointer, currentTy)
            | descend (pointer, currentTy, index :: rest) =
                let
                  val fieldPtr =
                    B.getelementptr (cx, "place.fieldp", storageTy currentTy,
                                     pointer,
                                     [("i32", "0"), ("i32", Int.toString index)])
                  val nextTy = LlvmValue.elementType cx currentTy index
                in
                  descend (fieldPtr, nextTy, rest)
                end
          fun fromSlot (slot, rootTy, steps) =
            let
              val (address, finalTy) = descend (slot, rootTy, steps)
              fun loadReference () =
                let
                  val reg =
                    B.load (cx, "place.load", storageTy finalTy, address)
                in
                  { text = reg, ty = resultTy, const = false }
                end
            in
              case resultTy of
                Ir.TString => loadReference ()
              | Ir.TBorrow (Ir.TString, _) => loadReference ()
              | Ir.TBorrow (Ir.TData (n, _, _), _) =>
                  if InlineData.isInline n
                  then { text = address, ty = resultTy, const = false }
                  else loadReference ()
              | Ir.TBorrow (Ir.TArray _, _) => loadReference ()
              | Ir.TBorrow (Ir.TMap _, _) => loadReference ()
              | _ => { text = address, ty = resultTy, const = false }
            end
        in
          case LlvmMatch.placeSteps cx operand of
            SOME (rootName, steps) =>
              (case LlvmLocal.findLocalAddress cx locals rootName of
                 SOME (slot, rootTy) => fromSlot (slot, rootTy, steps)
               | NONE => fallback ())
          | NONE => fallback ()
        end
    | Ir.Closure (name, functionTy) => closureValue cx (name, functionTy)
    | Ir.ClosureRef (target, functionTy) => closureValue cx (target, functionTy)

    | Ir.MakeClosure {lam, captures, ty} =>
        let

          val lowerCapture =
            if #stackMode cx then
              fn capture =>
                let val value = lowerExpr cx locals capture
                in

                  LlvmRoot.storeValueIn
                    cx ("@yack_root_region", value,
                        LlvmLocal.irType cx capture)
                end
            else
              fn capture => lowerExpr cx locals capture
          val values = List.map lowerCapture captures
        in
          LlvmClosure.capturing cx (lam, ty, values)
        end
    | Ir.Apply (callee, arguments, resultTy) =>
        let
          val calleeType = LlvmLocal.irType cx callee
          val calleeBase = lowerExpr cx locals callee
          val loweredArguments =

            LlvmClosure.adaptArguments
              cx
              (fn index =>
                 LowerEscapeSummary.applyKeeps
                   (!(#currentFunctionName cx), callee, index))
              ( List.map (lowerExpr cx locals) arguments
              , case calleeType of
                  Ir.TFun (params, _) => params
                | Ir.TClosure (_, params, _) => params
                | _ => []
              )
          val argumentText =
            String.concatWith ", "
              (List.map (fn value => typed value) loweredArguments)

          val calleeValue =
            case calleeType of
              Ir.TClosure _ =>
                if LlvmClosure.isClosureType (#ty calleeBase) then calleeBase

                else LlvmClosure.dynamic cx (false, calleeBase, calleeType)
            | _ => calleeBase
          val block =
            if LlvmClosure.isClosureType (#ty calleeValue)
            then SOME (#text calleeValue)
            else NONE
          val callArguments =
            if not (#stackMode cx) then
              LlvmClosure.callArguments
                { stackMode = false, region = "", dest = ""
                , block = block, arguments = argumentText }
            else
              let
                val regionSlot =
                  B.allocaEntry (cx, "applyregion", "%yack.region")
                val dest =
                  if (#stackMode cx) andalso not (List.null (!(#arenaMarks cx)))
                  then !(#currentRegionArg cx)
                  else if LlvmLocal.resultEscapes cx resultTy then !(#currentDestArg cx)
                  else !(#currentRegionArg cx)

                val _ = LlvmLocal.ensureRegionFor cx dest
              in
                LlvmClosure.callArguments
                  { stackMode = true
                  , region = "ptr " ^ regionSlot
                  , dest = "ptr " ^ dest
                  , block = block
                  , arguments = argumentText
                  }
              end
          val calleeText =
            case block of
              SOME _ =>
                LlvmClosure.code (cx, "closure.code", #text calleeValue)
            | NONE => #text calleeValue
        in
          if isUnit resultTy then
            ( B.callValueDiscard (cx, llvmTy resultTy, calleeText,
                                  callArguments)
            ; { text = "", ty = Ir.Unit, const = true }
            )
          else
            { text = B.callValue (cx, "closure.result", llvmTy resultTy,
                                  calleeText, callArguments)
            , ty = resultTy
            , const = false
            }
        end
end
