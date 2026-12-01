structure LlvmBuiltinArray =
struct
  open LlvmTypes
  structure B = LlvmBuild

  fun lower (cx : LlvmCtx.t) (locals, name, arguments, resultTy, siteRef) =
    let
      val freshLabel = LlvmEmit.freshLabel cx
      val lowerExpr = LlvmCtx.lowerExpr cx
      val allocStack = LlvmLocal.allocStack cx
      val currentRegionArg = #currentRegionArg cx
      val currentDestArg = #currentDestArg cx
      val storeRoot = #storeRoot cx
      val rootValue = LlvmRoot.rootValue cx
      val storeValue = LlvmRoot.storeValue cx
      val registerDirty = LlvmLocal.registerDirty cx
      val mayContainString = LlvmRoot.mayContainString cx
      val enterStoreRoot = LlvmRoot.enterStoreRoot cx
      val leaveStoreRoot = LlvmRoot.leaveStoreRoot cx
      val stackMode = #stackMode cx
      val inArena = fn () => not (List.null (!(#arenaMarks cx)))
      val coerce = LlvmValue.coerce cx
      val needsDrop = LlvmDrop.needsDrop
      val dropValue = LlvmDrop.dropValue cx
      val unitValue = { text = "", ty = Ir.Unit, const = true }
      val headerTy = "{ ptr, i64, i64, ptr }"
      val rootRegion = "@yack_root_region"

      fun ownerOf arrayValue =
        let
          val ownerPointer =
            B.getelementptr (cx, "arr.ownerp", headerTy, #text arrayValue,
                             [ ("i32", "0"), ("i32", "3") ])
          val owner = B.load (cx, "arr.owner", "ptr", ownerPointer)
        in
          owner
        end

      fun isDataType ty =
        case ty of
          Ir.TData (_, _, _) => true
        | _ => false

      fun dataNameOf ty =
        case ty of
          Ir.TData (name, _, _) => name
        | _ => ""

      fun allocRegion () =
        case Ir.baseSite (!siteRef) of
          Ir.Current => !currentRegionArg
        | Ir.Destination => !currentDestArg
        | Ir.Root => "@yack_root_region"
        | Ir.NativeStack => !currentDestArg

      fun allocInRegion region size =
        if stackMode then
          ( LlvmLocal.ensureRegionFor cx region
          ; B.call (cx, "arr.alloc", "ptr", "yack_region_alloc",
                    "ptr " ^ region ^ ", i64 " ^ size)
          )
        else
          B.call (cx, "arr.alloc", "ptr", "yack_root_alloc",
                  "i64 " ^ size)

      fun allocDirect region size =
        if stackMode then
          ( LlvmLocal.ensureRegionFor cx region
          ; B.call (cx, "arr.alloc.direct", "ptr", "yack_region_alloc_direct",
                    "ptr " ^ region ^ ", i64 " ^ size)
          )
        else
          B.call (cx, "arr.alloc.direct", "ptr", "yack_root_alloc",
                  "i64 " ^ size)

      fun allocBytes size =
        case Ir.baseSite (!siteRef) of
          Ir.Current => allocInRegion (allocRegion ()) size
        | Ir.Root =>
            B.call (cx, "arr.alloc", "ptr", "yack_root_alloc",
                    "i64 " ^ size)
        | _ => allocDirect (allocRegion ()) size

      fun ownerValue () =
        if stackMode then allocRegion () else "null"

      fun allocationOwner arrayValue =
        if stackMode andalso inArena () then "@yack_root_region"
        else ownerOf arrayValue

      fun storeTarget arrayValue =
        if not stackMode then "null" else ownerOf arrayValue

      fun lowerInOwner (arrayValue, argument) =
        let
          val owner = allocationOwner arrayValue
          val elementTy =
            case #ty arrayValue of
              Ir.TArray ty => ty
            | Ir.TBorrow (Ir.TArray ty, _) => ty
            | _ => Ir.Unit
          val needsRoot = mayContainString elementTy
          val previous = !currentDestArg
          val previousRoot = !storeRoot
          val _ = currentDestArg := owner
          val _ = storeRoot := needsRoot
          val _ = if needsRoot then enterStoreRoot () else ()
          val value = lowerExpr locals argument
          val _ = if needsRoot then leaveStoreRoot () else ()
          val _ = storeRoot := previousRoot
          val _ = currentDestArg := previous
        in
          value
        end

      fun isPush name =
        name = "array_push" orelse name = "array_push_unchecked"

      fun isSet name =
        name = "array_set" orelse name = "array_set_unchecked" orelse
        name = "array_kernel_write"

      fun lowerArguments () =
        case arguments of
          [valueArgument, countArgument] =>
            if name = "array_make" then
              let
                val elementTy =
                  case resultTy of
                    Ir.TArray ty => ty
                  | _ => Ir.Unit
                val previous = !currentDestArg
                val previousRoot = !storeRoot
                val needsRoot = mayContainString elementTy
                val _ =
                  if stackMode then
                    currentDestArg :=
                      (if inArena () then "@yack_root_region"
                       else allocRegion ())
                  else ()
                val _ = storeRoot := needsRoot
                val _ = if needsRoot then enterStoreRoot () else ()
                val value = lowerExpr locals valueArgument
                val _ = if needsRoot then leaveStoreRoot () else ()
                val _ = storeRoot := previousRoot
                val value = storeValue (!currentDestArg, value, elementTy)
                val _ = currentDestArg := previous
                val count = lowerExpr locals countArgument
              in
                [value, count]
              end
            else if isPush name then
              let val arrayValue = lowerExpr locals valueArgument in
                [arrayValue, lowerInOwner (arrayValue, countArgument)]
              end
            else
              List.map (lowerExpr locals) arguments
        | [arrayArgument, indexArgument, valueArgument] =>
            if isSet name then
              let
                val arrayValue = lowerExpr locals arrayArgument
                val indexValue = lowerExpr locals indexArgument
              in
                [ arrayValue
                , indexValue
                , lowerInOwner (arrayValue, valueArgument)
                ]
              end
            else
              List.map (lowerExpr locals) arguments
        | _ => List.map (lowerExpr locals) arguments

      val lowered = lowerArguments ()

      fun elementTypeOf value =
        case #ty value of
          Ir.TArray elementTy => elementTy
        | Ir.TBorrow (Ir.TArray elementTy, _) => elementTy
        | _ => Ir.Unit

      fun fieldPointer value index =
        B.getelementptr (cx, "arr.fieldp", headerTy, #text value,
                         [ ("i32", "0"), ("i32", Int.toString index) ])

      fun loadField value index storage =
        let
          val pointer = fieldPointer value index
        in
          B.load (cx, "arr.field", storage, pointer)
        end

      fun elementSize elementTy =
        B.storageSize (cx, "arr.esize", storageTy elementTy)

      fun index64 index =
        B.sext (cx, "arr.index", "i32", #text index, "i64")

      fun storeElement (data, index, value, elementTy) =
        if isUnit elementTy then ()
        else
          let
            val pointer =
              B.getelementptr (cx, "arr.elementp", storageTy elementTy, data,
                               [ ("i64", index) ])
            val coerced = coerce (value, elementTy)
          in
            B.store (cx, storageTy elementTy, #text coerced, pointer)
          end

      fun loadElement (data, index, elementTy) =
        if isUnit elementTy then unitValue
        else
          let
            val pointer =
              B.getelementptr (cx, "arr.elementp", storageTy elementTy, data,
                               [ ("i64", index) ])
            val reg = B.load (cx, "arr.element", storageTy elementTy, pointer)
          in
            { text = reg, ty = elementTy, const = false }
          end

      fun abortUnlessBelowAfter (indexValue, limit, beforeAbort) =
        let
          val outside =
            B.icmp (cx, "arr.outside", "uge", "i64", indexValue, limit)
          val abortLabel = freshLabel "arr.oob"
          val okLabel = freshLabel "arr.inbounds"
        in
          B.condBrWeights (cx, outside, abortLabel, okLabel, 1, 1048575);
          B.label (cx, abortLabel);
          beforeAbort ();
          B.callVoid (cx, "yack_abort_bounds",
                      "i64 " ^ indexValue ^ ", i64 " ^ limit);
          B.unreachable cx;
          B.label (cx, okLabel)
        end

      fun abortUnlessBelow (indexValue, limit) =
        abortUnlessBelowAfter (indexValue, limit, fn () => ())

      fun holePath (Ir.TData (name, _, _)) =
            if InlineData.isInline name then SOME ([1], true)
            else SOME ([], false)
        | holePath (Ir.TArray _) = SOME ([], false)
        | holePath (Ir.TMap _) = SOME ([], false)
        | holePath (Ir.TFun _) = SOME ([], false)
        | holePath (Ir.TClosure _) = SOME ([], false)
        | holePath (Ir.TTuple types) = firstHole (types, 0)
        | holePath (Ir.TRecord (fields, _)) =
            firstHole (List.map #2 fields, 0)
        | holePath _ = NONE
      and firstHole ([], _) = NONE
        | firstHole (ty :: rest, index) =
            (case holePath ty of
               SOME (path, isFlag) => SOME (index :: path, isFlag)
             | NONE => firstHole (rest, index + 1))

      fun loadLive (data, indexValue, elementTy) =
        let
          val element = loadElement (data, indexValue, elementTy)
        in
          case holePath elementTy of
            NONE => element
          | SOME (path, isFlag) =>
              let
                val pointer =
                  if List.null path then #text element
                  else
                    B.extractvaluePath (cx, "arr.holeptr",
                                        storageTy elementTy, #text element,
                                        path)
                val isHole =
                  if isFlag then
                    B.icmp (cx, "arr.hole", "eq", "i1", pointer, "false")
                  else
                    B.icmp (cx, "arr.hole", "eq", "ptr", pointer, "null")
                val holeLabel = freshLabel "arr.taken"
                val liveLabel = freshLabel "arr.live"
              in
                B.condBrWeights (cx, isHole, holeLabel, liveLabel,
                                 1, 1048575);
                B.label (cx, holeLabel);
                B.callVoid (cx, "yack_abort_taken", "i64 " ^ indexValue);
                B.unreachable cx;
                B.label (cx, liveLabel);
                element
              end
        end

      fun guardedIndex (array, index) =
        let
          val data = loadField array 0 "ptr"
          val length = loadField array 1 "i64"
          val indexValue = index64 index
        in
          abortUnlessBelow (indexValue, length);
          (data, indexValue)
        end

      fun lowerLength array =
        let
          val length = loadField array 1 "i64"
          val length32 = B.trunc (cx, "arr.length", "i64", length, "i32")
        in
          { text = length32, ty = Ir.Int 32, const = false }
        end

      fun lowerGet array index _ =
        let
          val elementTy = elementTypeOf array
          val (data, indexValue) = guardedIndex (array, index)
        in
          loadLive (data, indexValue, elementTy)
        end

      fun lowerBorrowGet (array, index, resultTy) =
        let
          val elementTy = elementTypeOf array
        in
          if isUnit elementTy then
            ( ignore (guardedIndex (array, index)); unitValue )
          else
            case resultTy of
              Ir.TString => lowerGet array index true
            | Ir.TBorrow (Ir.TString, _) => lowerGet array index true
            | _ =>
                let
                  val (data, indexValue) = guardedIndex (array, index)
                  val element = loadLive (data, indexValue, elementTy)
                in
                  if boxedBorrowType elementTy then
                    { text = #text element, ty = resultTy, const = false }
                  else

                    let
                      val slot =
                        B.getelementptr (cx, "arr.borrow.elementp",
                                         storageTy elementTy, data,
                                         [ ("i64", indexValue) ])
                    in
                      { text = slot, ty = resultTy, const = false }
                    end
                end
        end

      fun lowerTake array index =
        let
          val elementTy = elementTypeOf array
          val (data, indexValue) = guardedIndex (array, index)
        in
          if isUnit elementTy then unitValue
          else
            let
              val element = loadLive (data, indexValue, elementTy)
              val pointer =
                B.getelementptr (cx, "arr.take.elementp", storageTy elementTy,
                                 data, [ ("i64", indexValue) ])
              val () =
                B.store (cx, storageTy elementTy, "zeroinitializer", pointer)
            in
              element
            end
        end

      fun lowerKernelDrop array index =
        let
          val elementTy = elementTypeOf array
          val data = loadField array 0 "ptr"
          val indexValue = index64 index
          val element = loadElement (data, indexValue, elementTy)
          val () =
            if stackMode andalso elementTy = Ir.TString then
              let val owner = ownerOf array in
                B.callVoid (cx, "yack_owner_recycle_string",
                            "ptr " ^ owner ^ ", " ^ LlvmTypes.stringTy ^
                            " " ^ #text element)
              end
            else if stackMode andalso isDataType elementTy then
              let val owner = ownerOf array in
                B.callVoid (cx, "yack_owner_drop_" ^ dataNameOf elementTy,
                            "ptr " ^ owner ^ ", " ^
                            dataParam (dataNameOf elementTy, #text element))
              end
            else if needsDrop elementTy then
              dropValue (element, elementTy)
            else ()
          val pointer =
            B.getelementptr (cx, "arr.drop.elementp", storageTy elementTy,
                             data, [ ("i64", indexValue) ])
          val () = B.store (cx, storageTy elementTy, "zeroinitializer", pointer)
        in
          unitValue
        end

      fun dropRejected (value, elementTy) () =
        if needsDrop elementTy then dropValue (value, elementTy) else ()

      fun lowerSet array index value _ =
        let
          val elementTy = elementTypeOf array
          val owner = if stackMode then ownerOf array else "null"
          val value = storeValue (storeTarget array, value, elementTy)
          val data = loadField array 0 "ptr"
          val length = loadField array 1 "i64"
          val indexValue = index64 index
          val _ = abortUnlessBelowAfter
                    (indexValue, length, dropRejected (value, elementTy))
          val _ =
            if not (needsDrop elementTy) then ()
            else
              let val old = loadElement (data, indexValue, elementTy) in
                if stackMode andalso elementTy = Ir.TString then

                  B.callVoid (cx, "yack_owner_recycle_string",
                              "ptr " ^ owner ^ ", " ^ LlvmTypes.stringTy ^
                              " " ^ #text old)
                else if stackMode andalso isDataType elementTy then

                  B.callVoid (cx, "yack_owner_drop_" ^
                              dataNameOf elementTy,
                              "ptr " ^ owner ^ ", " ^
                              dataParam (dataNameOf elementTy, #text old))
                else
                  dropValue (old, elementTy)
              end
        in
          storeElement (data, indexValue, value, elementTy);
          unitValue
        end

      fun lowerPut array index value rooted =
        let
          val elementTy = elementTypeOf array
          val value =
            if rooted then storeValue (storeTarget array, value, elementTy)
            else if registerDirty (array, #ty array) then value
            else storeValue (storeTarget array, value, elementTy)
          val data = loadField array 0 "ptr"
          val length = loadField array 1 "i64"
          val indexValue = index64 index
          val _ = abortUnlessBelowAfter
                    (indexValue, length, dropRejected (value, elementTy))
        in
          storeElement (data, indexValue, value, elementTy);
          unitValue
        end

      fun lowerPush array value checked =
        let
          val elementTy = elementTypeOf array
          val value = storeValue (storeTarget array, value, elementTy)
          val dataPointer = fieldPointer array 0
          val lengthPointer = fieldPointer array 1
          val capacityPointer = fieldPointer array 2
          val grow = freshLabel "arr.push.grow"
          val storeLabel = freshLabel "arr.push.store"
          val doneLabel = freshLabel "arr.push.done"
          val data0 = B.load (cx, "arr.push.data", "ptr", dataPointer)
          val length = B.load (cx, "arr.push.len", "i64", lengthPointer)
          val capacity = B.load (cx, "arr.push.cap", "i64", capacityPointer)
          val dataSlot = B.alloca (cx, "arr.push.dataslot", "ptr")
          val () = B.store (cx, "ptr", data0, dataSlot)
          val () =
            if checked then
              let
                val full =
                  B.icmp (cx, "arr.push.full", "sge", "i64", length,
                          capacity)
              in
                B.condBr (cx, full, grow, storeLabel)
              end
            else
              ( abortUnlessBelow (length, capacity)
              ; B.br (cx, storeLabel)
              )
          val () = B.label (cx, grow)
          val size = elementSize elementTy
          val isZero =
            B.icmp (cx, "arr.push.zero", "eq", "i64", capacity, "0")
          val doubled = B.shl (cx, "arr.push.doubled", "i64", capacity, "1")
          val nextCapacity =
            B.select (cx, "arr.push.nextcap", isZero, "i64", "4", doubled)
          val bytes =
            B.mul (cx, "arr.push.bytes", "i64", nextCapacity, size)
          val oldBytes =
            B.mul (cx, "arr.push.oldbytes", "i64", capacity, size)
          val grown =
            if stackMode then
              let
                val owner = allocationOwner array
                val extend =
                  B.call (cx, "arr.push.extend", "i1", "yack_region_extend",
                          "ptr " ^ owner ^ ", ptr " ^ data0 ^ ", i64 " ^
                          oldBytes ^ ", i64 " ^ bytes)
                val growLabel = LlvmEmit.freshLabel cx "arr.push.inplace"
                val freshLabel = LlvmEmit.freshLabel cx "arr.push.copy"
                val joinLabel = LlvmEmit.freshLabel cx "arr.push.grown.join"
                val () = B.condBr (cx, extend, growLabel, freshLabel)
                val () = B.label (cx, growLabel)
                val () = B.br (cx, joinLabel)
                val () = B.label (cx, freshLabel)
                val register =
                  B.call (cx, "arr.push.grown", "ptr",
                          "yack_region_alloc_direct",
                          "ptr " ^ owner ^ ", i64 " ^ bytes)
                val () =
                  B.callVoid (cx, "memcpy", "ptr " ^ register ^ ", ptr " ^
                              data0 ^ ", i64 " ^ oldBytes)

                val recycleOwner = if inArena () then ownerOf array else owner
                val () =
                  B.ownerRecycleBlock (cx, recycleOwner, data0, oldBytes)
                val () = B.br (cx, joinLabel)
                val () = B.label (cx, joinLabel)
              in
                B.phi (cx, "arr.push.mem", "ptr",
                       [(data0, growLabel), (register, freshLabel)])
              end
            else
              B.call (cx, "arr.push.grown", "ptr", "yack_root_realloc",
                      "ptr " ^ data0 ^ ", i64 " ^ oldBytes ^ ", i64 " ^ bytes)
          val () = B.store (cx, "ptr", grown, dataSlot)
          val () = B.store (cx, "ptr", grown, dataPointer)
          val () = B.store (cx, "i64", nextCapacity, capacityPointer)
          val () = B.br (cx, storeLabel)
          val () = B.label (cx, storeLabel)
          val data = B.load (cx, "arr.push.finaldata", "ptr", dataSlot)
          val () = storeElement (data, length, value, elementTy)
          val nextLength =
            B.add (cx, "arr.push.nextlen", "i64", length, "1")
          val () = B.store (cx, "i64", nextLength, lengthPointer)
          val () = B.br (cx, doneLabel)
          val () = B.label (cx, doneLabel)
        in
          unitValue
        end

      fun kernelField array fieldIndex =
        let
          val raw = loadField array fieldIndex "i64"
          val truncated =
            B.trunc (cx, "arr.kernel.field", "i64", raw, "i32")
        in
          { text = truncated, ty = Ir.Int 32, const = false }
        end

      fun kernelElementType array =
        case #ty array of
          Ir.TArray elementTy => elementTy
        | Ir.TBorrow (Ir.TArray elementTy, _) => elementTy
        | _ => Ir.Unit

      fun lowerKernelNew capacity =
        let
          val elementTy =
            case resultTy of
              Ir.TArray ty => ty
              | _ => Ir.Unit
          val capacity64 = index64 capacity
          val size = elementSize elementTy
          val header = allocBytes "32"
          val emptyLabel = freshLabel "arr.kernel.nodata"
          val initLabel = freshLabel "arr.kernel.data"
          val doneLabel = freshLabel "arr.kernel.donedata"
          fun storeHeaderField (index, storage, value) =
            let
              val pointer =
                fieldPointer { text = header, ty = resultTy, const = false }
                             index
            in
              B.store (cx, storage, value, pointer)
            end
          val dataSlot = B.alloca (cx, "arr.kernel.dataslot", "ptr")
          val negative =
            B.icmp (cx, "arr.kernel.negative", "sle", "i64", capacity64,
                    "0")
          val safeCapacity =
            B.select (cx, "arr.kernel.capacity", negative, "i64", "0",
                      capacity64)
          val bytes =
            B.mul (cx, "arr.kernel.bytes", "i64", safeCapacity, size)
          val () = B.condBr (cx, negative, emptyLabel, initLabel)
          val () = B.label (cx, emptyLabel)
          val () = B.store (cx, "ptr", "null", dataSlot)
          val () = B.br (cx, doneLabel)
          val () = B.label (cx, initLabel)
          val allocated = allocBytes bytes
          val () = B.store (cx, "ptr", allocated, dataSlot)
          val () = B.br (cx, doneLabel)
          val () = B.label (cx, doneLabel)
          val data = B.load (cx, "arr.kernel.data", "ptr", dataSlot)
          val () = storeHeaderField (0, "ptr", data)
          val () = storeHeaderField (1, "i64", "0")
          val () = storeHeaderField (2, "i64", safeCapacity)
          val () = storeHeaderField (3, "ptr", ownerValue ())
        in
          { text = header, ty = resultTy, const = false }
        end

      fun lowerKernelReserve (array, capacity) =
        let
          val elementTy = kernelElementType array
          val size = elementSize elementTy
          val wanted = index64 capacity
          val dataPointer = fieldPointer array 0
          val capacityPointer = fieldPointer array 2
          val growLabel = freshLabel "arr.reserve.grow"
          val doneLabel = freshLabel "arr.reserve.done"
          val data0 = B.load (cx, "arr.reserve.data", "ptr", dataPointer)
          val oldCapacity =
            B.load (cx, "arr.reserve.cap", "i64", capacityPointer)
          val enough =
            B.icmp (cx, "arr.reserve.enough", "sle", "i64", wanted,
                    oldCapacity)
          val () = B.condBr (cx, enough, doneLabel, growLabel)
          val () = B.label (cx, growLabel)
          val bytes = B.mul (cx, "arr.reserve.bytes", "i64", wanted, size)
          val oldBytes =
            B.mul (cx, "arr.reserve.oldbytes", "i64", oldCapacity, size)
          val shrinks =
            B.icmp (cx, "arr.reserve.shrinks", "slt", "i64", oldBytes,
                    bytes)
          val copiedBytes =
            B.select (cx, "arr.reserve.copied", shrinks, "i64", oldBytes,
                      bytes)
          val grown =
            if stackMode then
              let
                val owner = allocationOwner array
                val extend =
                  B.call (cx, "arr.reserve.extend", "i1",
                          "yack_region_extend",
                          "ptr " ^ owner ^ ", ptr " ^ data0 ^ ", i64 " ^
                          oldBytes ^ ", i64 " ^ bytes)

                val growLabel = LlvmEmit.freshLabel cx "arr.reserve.inplace"
                val freshLabel = LlvmEmit.freshLabel cx "arr.reserve.copy"
                val joinLabel = LlvmEmit.freshLabel cx "arr.reserve.grown.join"
                val () = B.condBr (cx, extend, growLabel, freshLabel)
                val () = B.label (cx, growLabel)
                val () = B.br (cx, joinLabel)
                val () = B.label (cx, freshLabel)
                val register =
                  B.call (cx, "arr.reserve.grown", "ptr",
                          "yack_region_alloc_direct",
                          "ptr " ^ owner ^ ", i64 " ^ bytes)
                val () =
                  B.callVoid (cx, "memcpy", "ptr " ^ register ^ ", ptr " ^
                              data0 ^ ", i64 " ^ copiedBytes)

                val recycleOwner = if inArena () then ownerOf array else owner
                val () =
                  B.ownerRecycleBlock (cx, recycleOwner, data0, oldBytes)
                val () = B.br (cx, joinLabel)
                val () = B.label (cx, joinLabel)
              in
                B.phi (cx, "arr.reserve.mem", "ptr",
                       [(data0, growLabel), (register, freshLabel)])
              end
            else
              B.call (cx, "arr.reserve.grown", "ptr", "yack_root_realloc",
                      "ptr " ^ data0 ^ ", i64 " ^ oldBytes ^ ", i64 " ^
                      bytes)
          val () = B.store (cx, "ptr", grown, dataPointer)
          val () = B.store (cx, "i64", wanted, capacityPointer)
          val () = B.br (cx, doneLabel)
          val () = B.label (cx, doneLabel)
        in
          unitValue
        end

      fun lowerKernelShrink (array, capacity) =
        let
          val elementTy = kernelElementType array
          val size = elementSize elementTy
          val wanted0 = index64 capacity
          val dataPointer = fieldPointer array 0
          val lengthPointer = fieldPointer array 1
          val capacityPointer = fieldPointer array 2
          val data0 = B.load (cx, "arr.shrink.data", "ptr", dataPointer)
          val oldCapacity =
            B.load (cx, "arr.shrink.cap", "i64", capacityPointer)
          val length0 =
            B.load (cx, "arr.shrink.len", "i64", lengthPointer)
          val negative =
            B.icmp (cx, "arr.shrink.negative", "slt", "i64", wanted0, "0")
          val atLeast0 =
            B.select (cx, "arr.shrink.atleast0", negative, "i64", length0,
                      wanted0)
          val below =
            B.icmp (cx, "arr.shrink.below", "slt", "i64", atLeast0, length0)
          val wanted =
            B.select (cx, "arr.shrink.wanted", below, "i64", length0,
                      atLeast0)
          val enough =
            B.icmp (cx, "arr.shrink.enough", "sge", "i64", wanted,
                    oldCapacity)
          val doLabel = freshLabel "arr.shrink.do"
          val doneLabel = freshLabel "arr.shrink.done"
          val () = B.condBr (cx, enough, doneLabel, doLabel)
          val () = B.label (cx, doLabel)
          val oldBytes =
            B.mul (cx, "arr.shrink.oldbytes", "i64", oldCapacity, size)
          val newBytes =
            B.mul (cx, "arr.shrink.newbytes", "i64", wanted, size)
          val empty =
            B.icmp (cx, "arr.shrink.empty", "eq", "i64", newBytes, "0")
          val emptyLabel = freshLabel "arr.shrink.empty"
          val copyLabel = freshLabel "arr.shrink.copy"
          val joinLabel = freshLabel "arr.shrink.join"
          val () = B.condBr (cx, empty, emptyLabel, copyLabel)
          val () = B.label (cx, emptyLabel)
          val () =
            if stackMode then
              let
                val owner = allocationOwner array
                val recycleOwner = if inArena () then ownerOf array else owner
              in
                B.ownerRecycleBlock (cx, recycleOwner, data0, oldBytes)
              end
            else
              B.callVoid (cx, "yack_free", "ptr " ^ data0)
          val () = B.store (cx, "ptr", "null", dataPointer)
          val () = B.br (cx, joinLabel)
          val () = B.label (cx, copyLabel)
          val grown =
            if stackMode then
              let
                val owner = allocationOwner array
                val register =
                  B.call (cx, "arr.shrink.grown", "ptr",
                          "yack_region_alloc_direct",
                          "ptr " ^ owner ^ ", i64 " ^ newBytes)
                val () =
                  B.callVoid (cx, "memcpy", "ptr " ^ register ^
                              ", ptr " ^ data0 ^ ", i64 " ^ newBytes)
                val recycleOwner = if inArena () then ownerOf array else owner
                val () =
                  B.ownerRecycleBlock (cx, recycleOwner, data0, oldBytes)
              in
                register
              end
            else
              B.call (cx, "arr.shrink.grown", "ptr", "yack_root_realloc",
                      "ptr " ^ data0 ^ ", i64 " ^ oldBytes ^ ", i64 " ^
                      newBytes)
          val () = B.store (cx, "ptr", grown, dataPointer)
          val () = B.br (cx, joinLabel)
          val () = B.label (cx, joinLabel)
          val () = B.store (cx, "i64", wanted, capacityPointer)
          val () = B.br (cx, doneLabel)
          val () = B.label (cx, doneLabel)
        in
          unitValue
        end

      fun lowerKernelSetLength (array, length) =
        let
          val pointer = fieldPointer array 1
          val value = index64 length
        in
          B.store (cx, "i64", value, pointer);
          unitValue
        end

      fun lowerKernelLoad (array, index) =
        let
          val elementTy = kernelElementType array
          val data = loadField array 0 "ptr"
          val indexValue = index64 index
        in
          loadLive (data, indexValue, elementTy)
        end

      fun lowerKernelBorrow (array, index, resultTy) =
        let
          val elementTy = kernelElementType array
        in
          case resultTy of
            Ir.TString => lowerKernelLoad (array, index)
          | Ir.TBorrow (Ir.TString, _) => lowerKernelLoad (array, index)
          | _ =>
              let
                val data = loadField array 0 "ptr"
                val indexValue = index64 index
                val element = loadLive (data, indexValue, elementTy)
              in
                if boxedBorrowType elementTy then
                  { text = #text element, ty = resultTy, const = false }
                else

                  let
                    val slot =
                      B.getelementptr (cx, "arr.kernel.borrowp",
                                       storageTy elementTy, data,
                                       [ ("i64", indexValue) ])
                  in
                    { text = slot, ty = resultTy, const = false }
                  end
              end
        end

      fun lowerKernelTake (array, index) =
        let
          val elementTy = kernelElementType array
          val data = loadField array 0 "ptr"
          val indexValue = index64 index
        in
          if isUnit elementTy then unitValue
          else
            let
              val element = loadLive (data, indexValue, elementTy)
              val pointer =
                B.getelementptr (cx, "arr.kernel.takep",
                                 storageTy elementTy, data,
                                 [ ("i64", indexValue) ])
              val () =
                B.store (cx, storageTy elementTy, "zeroinitializer", pointer)
            in
              element
            end
        end

      fun lowerKernelWrite (array, index, value) =
        let
          val elementTy = kernelElementType array
          val value = storeValue (storeTarget array, value, elementTy)
          val data = loadField array 0 "ptr"
          val indexValue = index64 index
        in
          storeElement (data, indexValue, value, elementTy);
          unitValue
        end

      fun lowerKernelFree array =
        let
          val elementTy = elementTypeOf array
          val _ = dropValue (array, Ir.TArray elementTy)
        in
          unitValue
        end

      fun lowerKernelAbort (index, length) =
        let
          val indexValue = index64 index
          val lengthValue = index64 length
        in
          B.callVoid (cx, "yack_abort_bounds",
                      "i64 " ^ indexValue ^ ", i64 " ^ lengthValue);
          unitValue
        end
    in
      case (name, lowered) of
        ("array_new", _) =>
          let
            val header = allocBytes "32"
            val dataPointer = fieldPointer { text = header, ty = resultTy
                                           , const = false } 0
            val () = B.store (cx, "ptr", "null", dataPointer)
            val lengthPointer = fieldPointer { text = header, ty = resultTy
                                             , const = false } 1
            val () = B.store (cx, "i64", "0", lengthPointer)
            val capacityPointer = fieldPointer { text = header, ty = resultTy
                                               , const = false } 2
            val () = B.store (cx, "i64", "0", capacityPointer)
            val ownerPointer = fieldPointer { text = header, ty = resultTy
                                            , const = false } 3
            val () = B.store (cx, "ptr", ownerValue (), ownerPointer)
          in
            { text = header, ty = resultTy, const = false }
          end
        | ("array_make", [value, count]) =>
          let
            val elementTy =
              case resultTy of
                Ir.TArray elementTy => elementTy
                | _ => Ir.Unit
            val loopLabel = freshLabel "arr.make.loop"
            val bodyLabel = freshLabel "arr.make.body"
            val doneLabel = freshLabel "arr.make.done"
            val count64 = index64 count
            val size = elementSize elementTy
            val negative =
              B.icmp (cx, "arr.make.negative", "slt", "i64", count64, "0")
            val safeCount =
              B.select (cx, "arr.make.count", negative, "i64", "0", count64)
            val small =
              B.icmp (cx, "arr.make.small", "slt", "i64", safeCount, "4")
            val capacity =
              B.select (cx, "arr.make.capacity", small, "i64", "4",
                        safeCount)
            val bytes = B.mul (cx, "arr.make.bytes", "i64", capacity, size)
            val data = allocBytes bytes
            val header = allocBytes "32"
            val dataPointer = fieldPointer { text = header, ty = resultTy
                                           , const = false } 0
            val () = B.store (cx, "ptr", data, dataPointer)
            val lengthPointer = fieldPointer { text = header, ty = resultTy
                                             , const = false } 1
            val () = B.store (cx, "i64", safeCount, lengthPointer)
            val capacityPointer = fieldPointer { text = header, ty = resultTy
                                               , const = false } 2
            val () = B.store (cx, "i64", capacity, capacityPointer)
            val ownerPointer = fieldPointer { text = header, ty = resultTy
                                            , const = false } 3
            val () = B.store (cx, "ptr", ownerValue (), ownerPointer)
            val indexSlot = B.alloca (cx, "arr.make.indexslot", "i64")
            val () = B.store (cx, "i64", "0", indexSlot)
            val () = B.br (cx, loopLabel)
            val () = B.label (cx, loopLabel)
            val index = B.load (cx, "arr.make.index", "i64", indexSlot)
            val condition =
              B.icmp (cx, "arr.make.condition", "slt", "i64", index,
                      safeCount)
            val () = B.condBr (cx, condition, bodyLabel, doneLabel)
            val () = B.label (cx, bodyLabel)
            val () = storeElement (data, index, value, elementTy)
            val next = B.add (cx, "arr.make.next", "i64", index, "1")
            val () = B.store (cx, "i64", next, indexSlot)
            val () = B.br (cx, loopLabel)
            val () = B.label (cx, doneLabel)
          in
            { text = header, ty = resultTy, const = false }
          end
      | ("array_make_uninit", [count]) =>
          let
            val elementTy =
              case resultTy of
                Ir.TArray elementTy => elementTy
                | _ => Ir.Unit
            val count64 = index64 count
            val size = elementSize elementTy
            val negative =
              B.icmp (cx, "arr.uninit.negative", "slt", "i64", count64, "0")
            val safeCount =
              B.select (cx, "arr.uninit.count", negative, "i64", "0",
                        count64)
            val small =
              B.icmp (cx, "arr.uninit.small", "slt", "i64", safeCount, "4")
            val capacity =
              B.select (cx, "arr.uninit.capacity", small, "i64", "4",
                        safeCount)
            val bytes =
              B.mul (cx, "arr.uninit.bytes", "i64", capacity, size)
            val data = allocBytes bytes

            val noHugeDo = freshLabel "arr.uninit.nohuge.do"
            val noHugeSkip = freshLabel "arr.uninit.nohuge.skip"
            val noHugeAddr =
              B.ptrtoint (cx, "arr.uninit.nohuge.addr", "ptr", data, "i64")
            val noHugeEnd =
              B.add (cx, "arr.uninit.nohuge.end", "i64", noHugeAddr, bytes)
            val noHugePage =
              B.add (cx, "arr.uninit.nohuge.page", "i64", noHugeAddr, "4095")
            val noHugeStart =
              B.andb (cx, "arr.uninit.nohuge.start", "i64", noHugePage,
                      "-4096")
            val noHugeStop =
              B.andb (cx, "arr.uninit.nohuge.stop", "i64", noHugeEnd,
                      "-4096")
            val noHugeSize =
              B.sub (cx, "arr.uninit.nohuge.size", "i64", noHugeStop,
                     noHugeStart)
            val noHugeEmpty =
              B.icmp (cx, "arr.uninit.nohuge.empty", "uge", "i64",
                      noHugeStart, noHugeStop)
            val () = B.condBr (cx, noHugeEmpty, noHugeSkip, noHugeDo)
            val () = B.label (cx, noHugeDo)
            val noHugePtr =
              B.inttoptr (cx, "arr.uninit.nohuge.ptr", "i64", noHugeStart,
                          "ptr")
            val _ =
              B.call (cx, "arr.uninit.nohuge", "i32", "madvise",
                      "ptr " ^ noHugePtr ^ ", i64 " ^ noHugeSize ^
                      ", i32 15")
            val () = B.br (cx, noHugeSkip)
            val () = B.label (cx, noHugeSkip)
            val header = allocBytes "32"
            val dataPointer = fieldPointer { text = header, ty = resultTy
                                           , const = false } 0
            val () = B.store (cx, "ptr", data, dataPointer)
            val lengthPointer = fieldPointer { text = header, ty = resultTy
                                             , const = false } 1
            val () = B.store (cx, "i64", safeCount, lengthPointer)
            val capacityPointer = fieldPointer { text = header, ty = resultTy
                                               , const = false } 2
            val () = B.store (cx, "i64", capacity, capacityPointer)
            val ownerPointer = fieldPointer { text = header, ty = resultTy
                                            , const = false } 3
            val () = B.store (cx, "ptr", ownerValue (), ownerPointer)
          in
            { text = header, ty = resultTy, const = false }
          end
      | ("array_length", [array]) =>
          lowerLength array
      | ("array_length_borrow", [array]) =>
          lowerLength array
      | ("array_get", [array, index]) =>
          lowerGet array index true
      | ("array_get_unchecked", [array, index]) =>
          lowerGet array index false
      | ("array_get_borrow", [array, index]) =>
          lowerBorrowGet (array, index, resultTy)
      | ("array_get_borrow_view", [array, index]) =>
          lowerBorrowGet (array, index, resultTy)
      | ("array_get_copy_borrow", [array, index]) =>
          lowerGet array index true
      | ("array_take", [array, index]) =>
          lowerTake array index
      | ("array_put", [array, index, value]) =>
          lowerPut array index value true
      | ("array_put_arena", [array, index, value]) =>
          lowerPut array index value false
      | ("array_set", [array, index, value]) =>
          lowerSet array index value true
      | ("array_set_unchecked", [array, index, value]) =>
          lowerSet array index value false
      | ("array_push", [array, value]) =>
          lowerPush array value true
      | ("array_push_unchecked", [array, value]) =>
          lowerPush array value false
      | ("array_kernel_new", [capacity]) => lowerKernelNew capacity
      | ("array_kernel_length", [array]) => kernelField array 1
      | ("array_kernel_capacity", [array]) => kernelField array 2
      | ("array_kernel_load", [array, index]) => lowerKernelLoad (array, index)
      | ("array_kernel_borrow", [array, index]) =>
          lowerKernelBorrow (array, index, resultTy)
      | ("array_kernel_take", [array, index]) => lowerKernelTake (array, index)
      | ("array_kernel_drop", [array, index]) => lowerKernelDrop array index
      | ("array_kernel_write", [array, index, value]) =>
          lowerKernelWrite (array, index, value)
      | ("array_kernel_reserve", [array, capacity]) =>
          lowerKernelReserve (array, capacity)
      | ("array_kernel_shrink", [array, capacity]) =>
          lowerKernelShrink (array, capacity)
      | ("array_kernel_set_length", [array, length]) =>
          lowerKernelSetLength (array, length)
      | ("array_kernel_bounds_abort", [index, length]) =>
          lowerKernelAbort (index, length)
      | ("array_kernel_free", [array]) => lowerKernelFree array
      | _ => unitValue
    end

end
