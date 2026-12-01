structure LlvmDrop =
struct
  open LlvmTypes
  structure B = LlvmBuild

      fun needsDrop ty =
        case ty of
          Ir.Int _ => false
        | Ir.Float _ => false
        | Ir.Bool => false
        | Ir.Unit => false
        | Ir.TBorrow _ => false
        | Ir.TToken => false
        | Ir.TResource => false
        | Ir.TTuple _ => true
        | Ir.TRecord (_, _) => true
        | Ir.TData (_, _, _) => true
        | Ir.TString => true
        | Ir.TCPtr => false
        | Ir.TExternPtr _ => false
        | Ir.TArray _ => true
        | Ir.TMap _ => true
        | Ir.TFun _ => false

        | Ir.TClosure (Ir.Once, _, _) => false
        | Ir.TClosure (Ir.AtMost, _, _) => true

      fun dropValue (cx : LlvmCtx.t) (value : value, ty : Ir.ty) =
        dropValueSkipping cx (value, ty, [])

      and dropValueSkipping (cx : LlvmCtx.t) (value : value, ty : Ir.ty,
                             skip : int list list) =
        let
          fun dropValueHere (value, ty) = dropValue cx (value, ty)
          fun dropValueSkippingHere (value, ty, skip) =
            dropValueSkipping cx (value, ty, skip)

          fun skippedWhole index =
            List.exists (fn path => path = [index]) skip

          fun subPaths index =
            List.mapPartial
              (fn path =>
                case path of
                  head :: rest =>
                    if head = index andalso not (List.null rest) then
                      SOME rest
                    else NONE
                | [] => NONE)
              skip
        in
          case ty of
            Ir.TData (name, _, _) =>
              if List.null skip then
                B.callVoid (cx, "yack_drop_" ^ name,
                            dataParam (name, #text value))
              else ()
          | Ir.TTuple types =>
              let
                fun loop (index, remaining) =
                  case remaining of
                    [] => ()
                  | fieldTy :: rest =>
                      ( if skippedWhole index then ()
                        else
                          let
                            val reg =
                              B.extractvalue (cx, "dropfield", llvmTy ty,
                                              #text value, index)
                          in
                            dropValueSkippingHere
                              ( { text = reg, ty = fieldTy, const = false }
                              , fieldTy
                              , subPaths index )
                          end
                      ; loop (index + 1, rest) )
              in
                loop (0, types)
              end
          | Ir.TRecord (fields, _) =>
              let
                fun loop (index, remaining) =
                  case remaining of
                    [] => ()
                  | (_, fieldTy) :: rest =>
                      ( if skippedWhole index then ()
                        else
                          let
                            val reg =
                              B.extractvalue (cx, "dropfield", llvmTy ty,
                                              #text value, index)
                          in
                            dropValueSkippingHere
                              ( { text = reg, ty = fieldTy, const = false }
                              , fieldTy
                              , subPaths index )
                          end
                      ; loop (index + 1, rest) )
              in
                loop (0, fields)
              end
          | Ir.TString =>
              Str.drop (cx, #text value)
          | Ir.TArray elementTy =>
              let
                val header = #text value
                val dropElements = needsDrop elementTy
                val isNull =
                  B.icmp (cx, "arr.dropl.null", "eq", "ptr", header, "null")
                val freeLabel = LlvmEmit.freshLabel cx "arr.dropl.free"
                val doneLabel = LlvmEmit.freshLabel cx "arr.dropl.done"
                val dropLabel = LlvmEmit.freshLabel cx "arr.dropl.drop"
                val loopLabel = LlvmEmit.freshLabel cx "arr.dropl.loop"
                val bodyLabel = LlvmEmit.freshLabel cx "arr.dropl.body"

                fun freeData data =
                  if #stackMode cx then
                    let
                      val capacityPtr =
                        B.getelementptr (cx, "arr.dropl.capp",
                                         "{ ptr, i64, i64, ptr }", header,
                                         [ ("i32", "0"), ("i32", "2") ])
                      val capacity =
                        B.load (cx, "arr.dropl.cap", "i64", capacityPtr)
                      val elementBytes =
                        B.storageSize (cx, "arr.dropl.esize",
                                       storageTy elementTy)
                      val bytes =
                        B.mul (cx, "arr.dropl.bytes", "i64", capacity,
                               elementBytes)
                      val ownerPtr =
                        B.getelementptr (cx, "arr.dropl.ownerp",
                                         "{ ptr, i64, i64, ptr }", header,
                                         [ ("i32", "0"), ("i32", "3") ])
                      val owner =
                        B.load (cx, "arr.dropl.owner", "ptr", ownerPtr)
                    in
                      B.ownerRecycleBlock (cx, owner, data, bytes)
                    end
                  else
                    B.callVoid (cx, "yack_free", "ptr " ^ data)
                fun freeHeader data =
                  ( freeData data
                  ; B.callVoid (cx, "yack_free", "ptr " ^ header)
                  ; B.br (cx, doneLabel)
                  ; B.label (cx, doneLabel)
                  )
                val () =
                  B.condBr (cx, isNull, doneLabel,
                            if dropElements then dropLabel else freeLabel)
                val () =
                  if dropElements then
                    let
                      val () = B.label (cx, dropLabel)
                      val dataPtr =
                        B.getelementptr (cx, "arr.dropl.datap",
                                         "{ ptr, i64, i64, ptr }", header,
                                         [ ("i32", "0"), ("i32", "0") ])
                      val data = B.load (cx, "arr.dropl.data", "ptr", dataPtr)
                      val lengthPtr =
                        B.getelementptr (cx, "arr.dropl.lenp",
                                         "{ ptr, i64, i64, ptr }", header,
                                         [ ("i32", "0"), ("i32", "1") ])
                      val length =
                        B.load (cx, "arr.dropl.len", "i64", lengthPtr)
                      val indexSlot =
                        B.alloca (cx, "arr.dropl.indexslot", "i64")
                      val () = B.store (cx, "i64", "0", indexSlot)
                      val () = B.br (cx, loopLabel)
                      val () = B.label (cx, loopLabel)
                      val index =
                        B.load (cx, "arr.dropl.index", "i64", indexSlot)
                      val condition =
                        B.icmp (cx, "arr.dropl.condition", "slt", "i64",
                                index, length)
                      val () = B.condBr (cx, condition, bodyLabel, freeLabel)
                      val () = B.label (cx, bodyLabel)
                      val elementPtr =
                        B.getelementptr (cx, "arr.dropl.elementp",
                                         storageTy elementTy, data,
                                         [ ("i64", index) ])
                      val element =
                        B.load (cx, "arr.dropl.element",
                                storageTy elementTy, elementPtr)
                      val () =
                        dropValueHere ( { text = element, ty = elementTy
                                        , const = false }
                                      , elementTy )
                      val next =
                        B.add (cx, "arr.dropl.next", "i64", index, "1")
                      val () = B.store (cx, "i64", next, indexSlot)
                      val () = B.br (cx, loopLabel)
                    in
                      B.label (cx, freeLabel);
                      freeHeader data
                    end
                  else
                    ( B.label (cx, freeLabel)
                    ; let
                        val dataPtr =
                          B.getelementptr (cx, "arr.dropl.datap",
                                           "{ ptr, i64, i64, ptr }", header,
                                           [ ("i32", "0"), ("i32", "0") ])
                        val data =
                          B.load (cx, "arr.dropl.data", "ptr", dataPtr)
                      in
                        freeHeader data
                      end )
              in
                ()
              end
          | Ir.TMap valueTy =>
              let
                val header = #text value
                val headerTy = "{ ptr, i64, i64, i64, ptr }"
                val entryTy = LlvmTypes.mapEntryTy valueTy
                val isNull =
                  B.icmp (cx, "map.dropl.null", "eq", "ptr", header, "null")
                val bodyLabel = LlvmEmit.freshLabel cx "map.dropl.body"
                val dropLabel = LlvmEmit.freshLabel cx "map.dropl.drop"
                val loopLabel = LlvmEmit.freshLabel cx "map.dropl.loop"
                val dropEntry = LlvmEmit.freshLabel cx "map.dropl.entry"
                val freeLabel = LlvmEmit.freshLabel cx "map.dropl.free"
                val doneLabel = LlvmEmit.freshLabel cx "map.dropl.done"
                val () = B.condBr (cx, isNull, doneLabel, bodyLabel)
                val () = B.label (cx, bodyLabel)
                val dataPtr =
                  B.getelementptr (cx, "map.dropl.datap", headerTy, header,
                                   [ ("i32", "0"), ("i32", "0") ])
                val data = B.load (cx, "map.dropl.data", "ptr", dataPtr)
                val capacityPtr =
                  B.getelementptr (cx, "map.dropl.capp", headerTy, header,
                                   [ ("i32", "0"), ("i32", "3") ])
                val capacity =
                  B.load (cx, "map.dropl.cap", "i64", capacityPtr)
                val indexSlot = B.alloca (cx, "map.dropl.idslot", "i64")
                val () = B.store (cx, "i64", "0", indexSlot)
                val () = B.br (cx, loopLabel)
                val () = B.label (cx, loopLabel)
                val index = B.load (cx, "map.dropl.index", "i64", indexSlot)
                val condition =
                  B.icmp (cx, "map.dropl.cond", "ult", "i64", index,
                          capacity)
                val () = B.condBr (cx, condition, dropLabel, freeLabel)
                val () = B.label (cx, dropLabel)
                val entryPtr =
                  B.getelementptr (cx, "map.dropl.entryp", entryTy, data,
                                   [ ("i64", index) ])
                val state = B.load (cx, "map.dropl.state", "i32", entryPtr)
                val used =
                  B.icmp (cx, "map.dropl.used", "eq", "i32", state, "1")
                val () = B.condBr (cx, used, dropEntry, freeLabel ^ ".next")
                val () = B.label (cx, freeLabel ^ ".next")
                val nextSkip =
                  B.add (cx, "map.dropl.nextskip", "i64", index, "1")
                val () = B.store (cx, "i64", nextSkip, indexSlot)
                val () = B.br (cx, loopLabel)
                val () = B.label (cx, dropEntry)
                val keyPtr =
                  B.getelementptr (cx, "map.dropl.keyp", entryTy, entryPtr,
                                   [ ("i32", "0"), ("i32", "1") ])
                val key =
                  B.load (cx, "map.dropl.key", LlvmTypes.stringTy, keyPtr)
                val () = Str.drop (cx, key)
                val valuePtr =
                  B.getelementptr (cx, "map.dropl.valuep", entryTy, entryPtr,
                                   [ ("i32", "0"), ("i32", "2") ])
                val entryValue =
                  B.load (cx, "map.dropl.value", storageTy valueTy, valuePtr)
                val () =
                  dropValueHere ( { text = entryValue, ty = valueTy
                                  , const = false }
                                , valueTy )
                val next = B.add (cx, "map.dropl.next", "i64", index, "1")
                val () = B.store (cx, "i64", next, indexSlot)
                val () = B.br (cx, loopLabel)
                val () = B.label (cx, freeLabel)

                val () =
                  if #stackMode cx then
                    let
                      val entryBytes =
                        B.storageSize (cx, "map.dropl.esize", entryTy)
                      val bytes =
                        B.mul (cx, "map.dropl.bytes", "i64", capacity,
                               entryBytes)
                      val ownerPtr =
                        B.getelementptr (cx, "map.dropl.ownerp", headerTy,
                                         header,
                                         [ ("i32", "0"), ("i32", "4") ])
                      val owner =
                        B.load (cx, "map.dropl.owner", "ptr", ownerPtr)
                    in
                      B.ownerRecycleBlock (cx, owner, data, bytes)
                    end
                  else
                    B.callVoid (cx, "yack_free", "ptr " ^ data)
                val () = B.callVoid (cx, "yack_free", "ptr " ^ header)
                val () = B.br (cx, doneLabel)
                val () = B.label (cx, doneLabel)
              in
                ()
              end
          | Ir.TFun _ => ()
          | Ir.TClosure (Ir.Once, _, _) =>

              raise Fail
                ("llvm_drop: a `!` closure was planned for a drop " ^
                 "(Linear values are consumed by their call)")
          | Ir.TClosure (Ir.AtMost, _, _) =>
              LlvmClosure.dropBlock (cx, #text value)
          | _ => ()
        end

      fun releaseCell (cx : LlvmCtx.t) (dataName : string, ptrText : string) =
        if not (#stackMode cx) then
          B.freeCell (cx, dataName, ptrText)
        else

          ( if !(#currentRegionArg cx) = "%region" andalso
               StackPlan.regionUnused (#stackPlan cx)
                 (!(#currentFunctionName cx))
            then
              raise Fail ("internal: yack_cell_recycle emitted in `" ^
                          !(#currentFunctionName cx) ^
                          "`, which StackPlan marks regionUnused")
            else ()
          ; B.callVoid
            (cx, "yack_cell_recycle",
             "ptr " ^ !(#currentRegionArg cx) ^ ", ptr " ^
             !(#currentDestArg cx) ^ ", ptr " ^ ptrText ^ ", " ^
             B.typeSizeConst dataName)
          )

      fun freeIfHeap (cx : LlvmCtx.t) (value : value) =
        case #ty value of
          Ir.TData (dataName, _, _) =>
            if InlineData.isInline dataName then ()
            else
            let
              val flagPtr =
                B.getelementptrInbounds (cx, "free.flagp", "%" ^ dataName,
                                         #text value,
                                         [ ("i32", "0"), ("i32", "1") ])
              val flag = B.load (cx, "free.stack", "i1", flagPtr)
              val freeLabel = LlvmEmit.freshLabel cx "free.do"
              val doneLabel = LlvmEmit.freshLabel cx "free.done"
            in
              B.condBr (cx, flag, doneLabel, freeLabel);
              B.label (cx, freeLabel);

              releaseCell cx (dataName, #text value);
              B.br (cx, doneLabel);
              B.label (cx, doneLabel)
            end
        | _ => ()

end
