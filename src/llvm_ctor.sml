structure LlvmCtor =
struct
  open LlvmTypes
  structure B = LlvmBuild

  fun payload (cx : LlvmCtx.t) (value : value, elementTy : Ir.ty) =
    case (elementTy, #ty value) of
      (Ir.TClosure _, Ir.TFun _) =>
        let
          val text = #text value
          val name =
            if String.isPrefix "@" text then
              String.extract (text, 1, NONE)
            else text
        in
          LlvmClosure.register (cx, name, elementTy);
          { text = LlvmClosure.blockRef name, ty = elementTy, const = true }
        end
    | _ => LlvmValue.coerce cx (value, elementTy)

  fun inlineCtor (cx : LlvmCtx.t)
      (definition : Ir.dataDef, constructor : string,
       argument : value option, resultTy : Ir.ty) =
    let
      val dataName = #name definition
      val structTy = LlvmData.dataStructTy definition
    in
      case LlvmValue.constructorInfo cx definition constructor of
        NONE => { text = "null", ty = resultTy, const = true }
      | SOME (tag, payloadField, argumentType) =>
          (case (argument, argumentType) of
             (SOME value, SOME elementTy) =>
               let
                 val tagged =
                   B.insertvalue (cx, "inl.tag", structTy, "zeroinitializer",
                                  "i32", Int.toString tag, 0)
                 val someValue =
                   B.insertvalue (cx, "inl.some", structTy, tagged,
                                  "i1", "true", 1)
                 val operand = payload cx (value, elementTy)
                 val (operandTy, operandText) = LlvmValue.insertOperand operand
                 val built =
                   B.insertvalue (cx, "inl.val", structTy, someValue,
                                  operandTy, operandText, payloadField)
               in
                 { text = built, ty = resultTy, const = false }
               end
           | _ =>
               { text = LlvmData.unitInitializer (definition, tag)
               , ty = resultTy
               , const = true
               })
    end

  fun lowerCtor (cx : LlvmCtx.t)
      (dataName : string, constructor : string, argument : value option,
       resultTy : Ir.ty, siteRef : Ir.site ref) =
    case LlvmValue.findData cx dataName of
      NONE => { text = "null", ty = resultTy, const = true }
    | SOME definition =>
      if InlineData.isInline dataName then
        inlineCtor cx (definition, constructor, argument, resultTy)
      else
        (case LlvmValue.constructorInfo cx definition constructor of
           NONE => { text = "null", ty = resultTy, const = true }
         | SOME (tag, payloadField, argumentType) =>
             (case argument of
                NONE =>
                  { text =
                      "@yack_unit_" ^ dataName ^ "_" ^
                      Int.toString tag
                  , ty = resultTy
                  , const = true
                  }
              | SOME _ =>
             let
               val structTy = "%" ^ dataName
               val site = !siteRef
               val base = Ir.baseSite site
               val native = (base = Ir.NativeStack)
               fun allocate () =
                 if native then
                   B.alloca (cx, "mem", structTy)
                 else if (#stackMode cx) then
                   let
                     val sizePtr =
                       B.getelementptr (cx, "sizeptr", structTy, "null",
                                        [("i32", "1")])
                     val size =
                       B.ptrtoint (cx, "size", "ptr", sizePtr, "i64")
                     val region =
                       case base of
                         Ir.Current => !(#currentRegionArg cx)
                       | Ir.Destination => !(#currentDestArg cx)
                       | Ir.Root => "@yack_root_region"
                       | Ir.NativeStack => !(#currentDestArg cx)
                   in
                     if base = Ir.Root then

                       B.call (cx, "mem", "ptr", "yack_root_alloc",
                               "i64 " ^ size)
                     else
                       ( LlvmLocal.ensureRegionFor cx region
                       ; B.call (cx, "mem", "ptr", "yack_region_alloc",
                                 "ptr " ^ region ^ ", i64 " ^ size)
                       )
                   end
                 else

                   B.allocCell (cx, "mem", dataName)

               val memory =
                 case site of
                   Ir.ReuseOf (key, from, _) =>
                     (case List.find
                             (fn (name, _) => name = key) (!(#reuseTokens cx)) of
                       NONE => allocate ()
                     | SOME (_, token) =>
                         let
                           val tokenText = #text token

                           val tokenTy = "%" ^ from
                           val cross = from <> dataName
                           val same = LlvmEmit.freshLabel cx "reuse.same"
                           val freshMem = LlvmEmit.freshLabel cx "reuse.fresh"
                           val join = LlvmEmit.freshLabel cx "reuse.join"
                           fun traceReuse () =
                             if Memory.traceEnabled () then
                               B.callVoid (cx, "yack_trace_reuse",
                                           "ptr " ^ tokenText)
                             else ()

                           val outlives =
                             #stackMode cx andalso base = Ir.Destination
                           val flagPtr =
                             B.getelementptrInbounds (cx, "reuse.flagp",
                               tokenTy, tokenText,
                               [("i32", "0"), ("i32", "1")])
                           val flag =
                             B.load (cx, "reuse.flag", "i1", flagPtr)

                           val sizeCheck =
                             LlvmEmit.freshLabel cx "reuse.sizes"
                           val entry =
                             if outlives then
                               LlvmEmit.freshLabel cx "reuse.check"
                             else if cross then sizeCheck
                             else same
                           val _ = B.condBr (cx, flag, freshMem, entry)

                           val _ =
                             if outlives then
                               let
                                 val stale =
                                   LlvmEmit.freshLabel cx "reuse.stale"
                                 val _ = B.label (cx, entry)
                                 val ok =
                                   B.call (cx, "reuse.ok", "i1",
                                           "yack_reuse_ok",
                                           "ptr " ^ !(#currentDestArg cx) ^
                                           ", ptr " ^ tokenText)
                                 val _ =
                                   B.condBr (cx, ok,
                                             if cross then sizeCheck else same,
                                             stale)
                                 val _ = B.label (cx, stale)
                                 val _ = LlvmDrop.releaseCell
                                           cx (from, tokenText)
                               in
                                 B.br (cx, freshMem)
                               end
                             else ()
                           val resizeEdge =
                             if cross then
                               let

                                 val resize =
                                   LlvmEmit.freshLabel cx "reuse.resize"
                                 val _ = B.label (cx, sizeCheck)
                                 val sizesEq =
                                   B.typeSizeEq (cx, "reuse.sizes",
                                     from, dataName)
                                 val _ =
                                   B.condBr (cx, sizesEq, same, resize)
                                 val _ = B.label (cx, same)
                                 val _ = traceReuse ()
                                 val _ = B.br (cx, join)
                                 val _ = B.label (cx, resize)
                                 val _ =
                                   LlvmDrop.releaseCell cx (from, tokenText)
                                 val resized = allocate ()
                                 val _ = B.br (cx, join)
                               in
                                 SOME (resized, resize)
                               end
                             else
                               (

                                 B.label (cx, same)
                               ; traceReuse ()
                               ; B.br (cx, join)
                               ; NONE )
                           val _ = B.label (cx, freshMem)
                           val freshMemory = allocate ()
                           val _ = B.br (cx, join)
                           val _ = B.label (cx, join)
                           val incoming =
                             (tokenText, same) ::
                             (freshMemory, freshMem) ::
                             (case resizeEdge of
                                SOME edge => [edge]
                              | NONE => [])
                         in
                           B.phi (cx, "mem", "ptr", incoming)
                         end)
                 | _ => allocate ()
               val tagPtr =
                 B.getelementptrInbounds (cx, "tagp", structTy, memory,
                                          [("i32", "0"), ("i32", "0")])
               val _ = B.store (cx, "i32", Int.toString tag, tagPtr)
               val stackPtr =
                 B.getelementptrInbounds (cx, "stackp", structTy, memory,
                                          [("i32", "0"), ("i32", "1")])
               val _ =
                 B.store (cx, "i1", (if native then "true" else "false"),
                          stackPtr)
               val _ =
                 case (argument, argumentType) of
                   (SOME value, SOME elementTy) =>
                     let
                       val payloadPtr =
                         B.getelementptrInbounds (cx, "payload", structTy,
                           memory,
                           [("i32", "0"), ("i32", Int.toString payloadField)])
                       val operand = payload cx (value, elementTy)
                       val (operandTy, operandText) =
                         LlvmValue.insertOperand operand
                     in
                       B.store (cx, operandTy, operandText, payloadPtr)
                     end
                 | _ => ()
             in
               { text = memory, ty = resultTy, const = false }
             end))
end
