structure LlvmBuiltinMap =
struct
  open LlvmTypes
  structure B = LlvmBuild

  fun lower (cx : LlvmCtx.t) (locals, name, arguments, resultTy, siteRef) =
    let
      val fresh = LlvmEmit.fresh cx
      val freshLabel = LlvmEmit.freshLabel cx
      val lowerExpr = LlvmCtx.lowerExpr cx
      val allocStack = LlvmLocal.allocStack cx
      val currentRegionArg = #currentRegionArg cx
      val bindLocal = LlvmLocal.bindLocal cx
      val findLocal = LlvmLocal.findLocal cx
      val coerce = LlvmValue.coerce cx
      val dropValue = LlvmDrop.dropValue cx
      val freeIfHeap = LlvmDrop.freeIfHeap cx
      val currentDestArg = #currentDestArg cx
      val storeRoot = #storeRoot cx
      val rootValue = LlvmRoot.rootValue cx
      val storeValue = LlvmRoot.storeValue cx
      val enterStoreRoot = LlvmRoot.enterStoreRoot cx
      val leaveStoreRoot = LlvmRoot.leaveStoreRoot cx
      val currentFunctionName = !(#currentFunctionName cx)
      val stackMode = #stackMode cx
  val inArena = fn () => not (List.null (!(#arenaMarks cx)))
      val unitValue = { text = "", ty = Ir.Unit, const = true }
      val headerTy = "{ ptr, i64, i64, i64, ptr }"
      val rootRegion = "@yack_root_region"

      fun allocRegion () =
        case Ir.baseSite (!siteRef) of
          Ir.Current => !currentRegionArg
        | Ir.Destination => !currentDestArg
        | Ir.Root => "@yack_root_region"
        | Ir.NativeStack => !currentDestArg

      fun allocInRegion region size =
        if stackMode then
          ( LlvmLocal.ensureRegionFor cx region
          ; B.call (cx, "map.alloc", "ptr", "yack_region_alloc",
                    "ptr " ^ region ^ ", i64 " ^ size)
          )
        else
          B.call (cx, "map.alloc", "ptr", "yack_root_alloc", "i64 " ^ size)

      fun allocDirect region size =
        if stackMode then
          ( LlvmLocal.ensureRegionFor cx region
          ; B.call (cx, "map.alloc.direct", "ptr", "yack_region_alloc_direct",
                    "ptr " ^ region ^ ", i64 " ^ size)
          )
        else
          B.call (cx, "map.alloc.direct", "ptr", "yack_root_alloc",
                  "i64 " ^ size)

      fun allocBytes size =
        case Ir.baseSite (!siteRef) of
          Ir.Current => allocInRegion (allocRegion ()) size
        | Ir.Root =>
            B.call (cx, "map.alloc", "ptr", "yack_root_alloc",
                    "i64 " ^ size)
        | _ => allocDirect (allocRegion ()) size

      fun ownerValue () =
        if stackMode then allocRegion () else "null"

      fun ownerOf mapValue =
        let
          val ownerPointer =
            B.getelementptr (cx, "map.ownerp", headerTy, #text mapValue,
                             [("i32", "0"), ("i32", "4")])
          val owner = B.load (cx, "map.owner", "ptr", ownerPointer)
        in
          owner
        end

      val lowered =
        case (name, arguments) of
          ("map_set",
           [(mapExpression, mapConsume),
            (keyExpression, keyConsume),
            (valueExpression, valueConsume)]) =>
            let
              val mapValue = lowerExpr locals mapExpression
              val valueTy =
                case #ty mapValue of
                  Ir.TMap ty => ty
                | Ir.TBorrow (Ir.TMap ty, _) => ty
                | _ => Ir.Unit
              val previousRoot = !storeRoot
              val _ = storeRoot := true
              val _ = enterStoreRoot ()
              val keyValue = lowerExpr locals keyExpression
              val previous = !currentDestArg
              val owner =
                if not stackMode then "null"
                else if inArena () then "@yack_root_region"
                else ownerOf mapValue
              val _ =
                if stackMode then currentDestArg := owner else ()
              val valueValue = lowerExpr locals valueExpression
              val _ = leaveStoreRoot ()
              val _ = currentDestArg := previous
              val _ = storeRoot := previousRoot
              val keyValue = storeValue (owner, keyValue, Ir.TString)
              val valueValue = storeValue (owner, valueValue, valueTy)
            in
              [ (mapValue, mapConsume)
              , (keyValue, keyConsume)
              , (valueValue, valueConsume)
              ]
            end
        | _ =>
            List.map
              (fn (expression, consume) =>
                (lowerExpr locals expression, consume))
              arguments

      fun valueTypeOf value =
        case #ty value of
          Ir.TMap valueTy => valueTy
        | Ir.TBorrow (Ir.TMap valueTy, _) => valueTy
        | _ => Ir.Unit

      fun entryTy valueTy = LlvmTypes.mapEntryTy valueTy

      fun fieldPointer value index =
        B.getelementptr (cx, "map.fieldp", headerTy, #text value,
                         [("i32", "0"), ("i32", Int.toString index)])

      fun loadField value index storage =
        let
          val pointer = fieldPointer value index
        in
          B.load (cx, "map.field", storage, pointer)
        end

      fun storeField value index storage contents =
        let val pointer = fieldPointer value index in
          B.store (cx, storage, contents, pointer)
        end

      fun entrySize valueTy =
        B.storageSize (cx, "map.esize", entryTy valueTy)

      fun entryPointer (data, index, valueTy) =
        B.getelementptr (cx, "map.entryp", entryTy valueTy, data,
                         [("i64", index)])

      fun entryField (entry, valueTy, index) =
        B.getelementptr (cx, "map.entryfield", entryTy valueTy, entry,
                         [("i32", "0"), ("i32", Int.toString index)])

      fun loadEntryKey (entry, valueTy) =
        let
          val pointer = entryField (entry, valueTy, 1)
        in
          B.load (cx, "map.key", stringTy, pointer)
        end

      fun loadEntryValue (entry, valueTy) =
        if isUnit valueTy then unitValue
        else
          let
            val pointer = entryField (entry, valueTy, 2)
            val reg = B.load (cx, "map.value", storageTy valueTy, pointer)
          in
            { text = reg, ty = valueTy, const = false }
          end

      fun loadEntryState (entry) =
        B.load (cx, "map.state", "i32", entry)

      fun storeEntryKey (entry, valueTy, key) =
        let val pointer = entryField (entry, valueTy, 1) in
          B.store (cx, stringTy, key, pointer)
        end

      fun storeEntryValue (entry, valueTy, value) =
        if isUnit valueTy then ()
        else
          let val pointer = entryField (entry, valueTy, 2) in
            B.store (cx, storageTy valueTy, #text value, pointer)
          end

      fun storeEntryState (entry, valueTy, state) =
        let val pointer = entryField (entry, valueTy, 0) in
          B.store (cx, "i32", Int.toString state, pointer)
        end

      fun dropKey (owner, key) =

        if stackMode then
          B.callVoid (cx, "yack_owner_recycle_string",
                      "ptr " ^ owner ^ ", " ^ stringTy ^ " " ^ key)
        else
          Str.drop (cx, key)

      fun isDataType ty =
        case ty of
          Ir.TData (_, _, _) => true
        | _ => false

      fun dataNameOf ty =
        case ty of
          Ir.TData (name, _, _) => name
        | _ => ""

      fun dropReplacedValue (owner, value, valueTy) =
        if stackMode andalso valueTy = Ir.TString then
          B.callVoid (cx, "yack_owner_recycle_string",
                      "ptr " ^ owner ^ ", " ^ stringTy ^ " " ^ #text value)
        else if stackMode andalso isDataType valueTy then
          B.callVoid (cx, "yack_owner_drop_" ^ dataNameOf valueTy,
                      "ptr " ^ owner ^ ", " ^
                      dataParam (dataNameOf valueTy, #text value))
        else
          dropValue (value, valueTy)

      fun hashKey key =
        B.call (cx, "map.hash", "i64", "yack_hash_string", stringTy ^ " " ^ key)

      fun keyEquals (left, right, doneLabel) =
        let
          val compareLabel = freshLabel "map.keycmp"
          val falseLabel = freshLabel "map.keyfalse"
          val leftData = Str.data (cx, left)
          val leftLen = Str.length (cx, left)
          val rightData = Str.data (cx, right)
          val rightLen = Str.length (cx, right)
          val sameLength =
            B.icmp (cx, "map.samelen", "eq", "i64", leftLen, rightLen)
          val _ = B.condBr (cx, sameLength, compareLabel, falseLabel)
          val _ = B.label (cx, compareLabel)
          val cmp =
            B.call (cx, "map.memcmp", "i32", "memcmp",
                    "ptr " ^ leftData ^ ", ptr " ^ rightData ^
                    ", i64 " ^ leftLen)
          val eq = B.icmp (cx, "map.keyeq", "eq", "i32", cmp, "0")
          val _ = B.br (cx, doneLabel)
          val _ = B.label (cx, falseLabel)
          val _ = B.br (cx, doneLabel)
          val _ = B.label (cx, doneLabel)
        in
          B.phi (cx, "map.keyres", "i1",
                 [(eq, compareLabel), ("false", falseLabel)])
        end

      fun emitGrow (map, valueTy) =
        let
          val dataPointer = fieldPointer map 0
          val lengthPointer = fieldPointer map 1
          val filledPointer = fieldPointer map 2
          val capacityPointer = fieldPointer map 3
          val size = entrySize valueTy
          val oldData = B.load (cx, "map.grow.olddata", "ptr", dataPointer)
          val oldCapacity =
            B.load (cx, "map.grow.oldcap", "i64", capacityPointer)
          val length = B.load (cx, "map.grow.len", "i64", lengthPointer)
          val isZero =
            B.icmp (cx, "map.grow.zero", "eq", "i64", oldCapacity, "0")
          val doubled = B.shl (cx, "map.grow.doubled", "i64", oldCapacity, "1")
          val newCapacity =
            B.select (cx, "map.grow.newcap", isZero, "i64", "8", doubled)
          val mask = B.sub (cx, "map.grow.mask", "i64", newCapacity, "1")
          val bytes = B.mul (cx, "map.grow.bytes", "i64", newCapacity, size)
          val newData =
            if stackMode then
              B.call (cx, "map.grow.newdata", "ptr",
                      "yack_region_alloc_direct",
                      "ptr " ^
                      (if inArena () then "@yack_root_region" else ownerOf map) ^
                      ", i64 " ^ bytes)
            else
              B.call (cx, "map.grow.newdata", "ptr", "yack_root_alloc",
                      "i64 " ^ bytes)
          val zeroLoop = freshLabel "map.grow.zeroloop"
          val zeroBody = freshLabel "map.grow.zerobody"
          val zeroDone = freshLabel "map.grow.zerodone"
          val zeroSlot = B.alloca (cx, "map.grow.zeroidx", "i64")
          val _ = B.store (cx, "i64", "0", zeroSlot)
          val _ = B.br (cx, zeroLoop)
          val _ = B.label (cx, zeroLoop)
          val zeroIndex = B.load (cx, "map.grow.zeroi", "i64", zeroSlot)
          val zeroCond =
            B.icmp (cx, "map.grow.zerocond", "ult", "i64", zeroIndex,
                    newCapacity)
          val _ = B.condBr (cx, zeroCond, zeroBody, zeroDone)
          val _ = B.label (cx, zeroBody)
          val zeroEntry =
            B.getelementptr (cx, "map.grow.zeroentry", entryTy valueTy,
                             newData, [("i64", zeroIndex)])
          val _ = B.store (cx, "i32", "0", zeroEntry)
          val zeroNext =
            B.add (cx, "map.grow.zeronext", "i64", zeroIndex, "1")
          val _ = B.store (cx, "i64", zeroNext, zeroSlot)
          val _ = B.br (cx, zeroLoop)
          val _ = B.label (cx, zeroDone)
          val moveLoop = freshLabel "map.grow.moveloop"
          val moveBody = freshLabel "map.grow.movebody"
          val moveSkip = freshLabel "map.grow.moveskip"
          val movePlace = freshLabel "map.grow.moveplace"
          val moveDone = freshLabel "map.grow.movedone"
          val moveSlot = B.alloca (cx, "map.grow.moveidx", "i64")
          val _ = B.store (cx, "i64", "0", moveSlot)
          val _ = B.br (cx, moveLoop)
          val _ = B.label (cx, moveLoop)
          val moveIndex = B.load (cx, "map.grow.movei", "i64", moveSlot)
          val moveCond =
            B.icmp (cx, "map.grow.movecond", "ult", "i64", moveIndex,
                    oldCapacity)
          val _ = B.condBr (cx, moveCond, moveBody, moveDone)
          val _ = B.label (cx, moveBody)
          val moveEntry =
            B.getelementptr (cx, "map.grow.moveentry", entryTy valueTy,
                             oldData, [("i64", moveIndex)])
          val moveState = B.load (cx, "map.grow.movestate", "i32", moveEntry)
          val moveUsed =
            B.icmp (cx, "map.grow.moveused", "eq", "i32", moveState, "1")
          val _ = B.condBr (cx, moveUsed, movePlace, moveSkip)
          val _ = B.label (cx, moveSkip)
          val moveNext =
            B.add (cx, "map.grow.movenext", "i64", moveIndex, "1")
          val _ = B.store (cx, "i64", moveNext, moveSlot)
          val _ = B.br (cx, moveLoop)
          val _ = B.label (cx, movePlace)
          val entryKey = loadEntryKey (moveEntry, valueTy)
          val entryValue = loadEntryValue (moveEntry, valueTy)
          val hash = hashKey entryKey
          val placedSlot =
            B.andb (cx, "map.grow.placed", "i64", hash, mask)
          val probeLoop = freshLabel "map.grow.probe"
          val probeBody = freshLabel "map.grow.probebody"
          val probeNext = freshLabel "map.grow.probenext"

          val probeNextIndex = fresh "map.grow.probenexti"
          val _ = B.br (cx, probeLoop)
          val _ = B.label (cx, probeLoop)
          val probeIndex =
            B.phi (cx, "map.grow.probei", "i64",
                   [(placedSlot, movePlace), (probeNextIndex, probeNext)])
          val probeEntry =
            B.getelementptr (cx, "map.grow.probeentry", entryTy valueTy,
                             newData, [("i64", probeIndex)])
          val probeState =
            B.load (cx, "map.grow.probestate", "i32", probeEntry)
          val probeEmpty =
            B.icmp (cx, "map.grow.probeempty", "eq", "i32", probeState, "0")
          val _ = B.condBr (cx, probeEmpty, probeBody, probeNext)
          val _ = B.label (cx, probeNext)
          val probeSum =
            B.add (cx, "map.grow.probesum", "i64", probeIndex, "1")

          val _ =
            B.raw (cx, probeNextIndex ^ " = and i64 " ^ probeSum ^ ", " ^
                       mask)
          val _ = B.br (cx, probeLoop)
          val _ = B.label (cx, probeBody)
          val _ = storeEntryState (probeEntry, valueTy, 1)
          val _ = storeEntryKey (probeEntry, valueTy, entryKey)
          val _ = storeEntryValue (probeEntry, valueTy, entryValue)
          val _ = B.br (cx, moveSkip)
          val _ = B.label (cx, moveDone)
          val _ =
            if stackMode then
              let
                val oldBytes =
                  B.mul (cx, "map.grow.oldbytes", "i64", oldCapacity,
                         entrySize valueTy)

                val _ =
                  B.ownerRecycleBlock (cx, ownerOf map, oldData, oldBytes)
              in
                ()
              end
            else
              B.callVoid (cx, "yack_free", "ptr " ^ oldData)
          val _ = B.store (cx, "ptr", newData, dataPointer)
          val _ = B.store (cx, "i64", newCapacity, capacityPointer)
          val _ = B.store (cx, "i64", length, filledPointer)
        in
          ()
        end

      fun emitProbe (map, key, nonEmpty, onFound, onMiss) =
        let
          val valueTy = valueTypeOf map
          val data = loadField map 0 "ptr"
          val capacity = loadField map 3 "i64"
          val lookupLabel = freshLabel "map.probe.lookup"
          val loopLabel = freshLabel "map.probe.loop"
          val checkLabel = freshLabel "map.probe.check"
          val matchLabel = freshLabel "map.probe.match"
          val foundLabel = freshLabel "map.probe.found"
          val missLabel = freshLabel "map.probe.miss"
          val advanceLabel = freshLabel "map.probe.advance"
          val keyDone = freshLabel "map.keydone"
          val _ =
            if nonEmpty then ()
            else
              let
                val isZero =
                  B.icmp (cx, "map.probe.zero", "eq", "i64", capacity, "0")
                val _ = B.condBr (cx, isZero, missLabel, lookupLabel)
              in
                ()
              end
          val _ =
            if nonEmpty then B.br (cx, lookupLabel)
            else ()
          val _ = B.label (cx, lookupLabel)
          val mask = B.sub (cx, "map.probe.mask", "i64", capacity, "1")
          val hash =
            B.call (cx, "map.probe.hash", "i64", "yack_hash_string",
                    stringTy ^ " " ^ #text key)
          val slot = B.andb (cx, "map.probe.slot", "i64", hash, mask)
          val slotSlot = B.alloca (cx, "map.probe.slotslot", "i64")
          val _ = B.store (cx, "i64", slot, slotSlot)
          val _ = B.br (cx, loopLabel)
          val _ = B.label (cx, loopLabel)
          val index = B.load (cx, "map.probe.index", "i64", slotSlot)
          val entry =
            B.getelementptr (cx, "map.probe.entry", entryTy valueTy, data,
                             [("i64", index)])
          val state = B.load (cx, "map.probe.state", "i32", entry)
          val isEmpty =
            B.icmp (cx, "map.probe.isempty", "eq", "i32", state, "0")
          val _ = B.condBr (cx, isEmpty, missLabel, checkLabel)
          val _ = B.label (cx, checkLabel)
          val isUsed =
            B.icmp (cx, "map.probe.isused", "eq", "i32", state, "1")
          val _ = B.condBr (cx, isUsed, matchLabel, advanceLabel)
          val _ = B.label (cx, matchLabel)
          val keyPointer = entryField (entry, valueTy, 1)
          val stored = B.load (cx, "map.probe.stored", stringTy, keyPointer)
          val compared = keyEquals (stored, #text key, keyDone)
          val _ = B.condBr (cx, compared, foundLabel, advanceLabel)
          val _ = B.label (cx, advanceLabel)
          val nextSum =
            B.add (cx, "map.probe.nextsum", "i64", index, "1")
          val nextIndex =
            B.andb (cx, "map.probe.next", "i64", nextSum, mask)
          val _ = B.store (cx, "i64", nextIndex, slotSlot)
          val _ = B.br (cx, loopLabel)
          val _ = B.label (cx, foundLabel)
          val _ = onFound entry
          val _ = B.label (cx, missLabel)
          val _ = onMiss entry
        in
          ()
        end

      fun dropConsumedKey (owner, key, consume) =
        if consume then dropKey (owner, #text key) else ()

      fun mapKeys map =
        let
          val valueTy = valueTypeOf map
          val mapData = loadField map 0 "ptr"
          val keyCount = loadField map 1 "i64"
          val mapCapacity = loadField map 3 "i64"
          val arrayHeaderTy = "{ ptr, i64, i64 }"
          val stringSize =
            B.storageSize (cx, "map.keys.ssize", storageTy Ir.TString)
          val small =
            B.icmp (cx, "map.keys.small", "slt", "i64", keyCount, "4")
          val capacity =
            B.select (cx, "map.keys.capacity", small, "i64", "4", keyCount)
          val bytes =
            B.mul (cx, "map.keys.bytes", "i64", capacity, stringSize)
          val entries = allocBytes bytes
          val header = allocBytes "32"
          val dataPtr =
            B.getelementptr (cx, "map.keys.datap", arrayHeaderTy, header,
                             [("i32", "0"), ("i32", "0")])
          val _ = B.store (cx, "ptr", entries, dataPtr)
          val lengthPtr =
            B.getelementptr (cx, "map.keys.lenp", arrayHeaderTy, header,
                             [("i32", "0"), ("i32", "1")])
          val _ = B.store (cx, "i64", keyCount, lengthPtr)
          val capacityPtr =
            B.getelementptr (cx, "map.keys.capp", arrayHeaderTy, header,
                             [("i32", "0"), ("i32", "2")])
          val _ = B.store (cx, "i64", capacity, capacityPtr)
          val ownerPtr =
            B.getelementptr (cx, "map.keys.ownerp",
                             "{ ptr, i64, i64, ptr }", header,
                             [("i32", "0"), ("i32", "3")])
          val _ = B.store (cx, "ptr", ownerValue (), ownerPtr)
          val indexSlot = B.alloca (cx, "map.keys.indexslot", "i64")
          val outSlot = B.alloca (cx, "map.keys.outslot", "i64")
          val _ = B.store (cx, "i64", "0", indexSlot)
          val _ = B.store (cx, "i64", "0", outSlot)
          val loopLabel = freshLabel "map.keys.loop"
          val bodyLabel = freshLabel "map.keys.body"
          val copyLabel = freshLabel "map.keys.copy"
          val skipLabel = freshLabel "map.keys.skip"
          val doneLabel = freshLabel "map.keys.done"
          val _ = B.br (cx, loopLabel)
          val _ = B.label (cx, loopLabel)
          val index = B.load (cx, "map.keys.index", "i64", indexSlot)
          val condition =
            B.icmp (cx, "map.keys.condition", "ult", "i64", index,
                    mapCapacity)
          val _ = B.condBr (cx, condition, bodyLabel, doneLabel)
          val _ = B.label (cx, bodyLabel)
          val entry =
            B.getelementptr (cx, "map.keys.entry", entryTy valueTy, mapData,
                             [("i64", index)])
          val state = B.load (cx, "map.keys.state", "i32", entry)
          val used =
            B.icmp (cx, "map.keys.used", "eq", "i32", state, "1")
          val _ = B.condBr (cx, used, copyLabel, skipLabel)
          val _ = B.label (cx, copyLabel)
          val storedKey = loadEntryKey (entry, valueTy)
          val copied =
            if not stackMode then
              B.call (cx, "map.keys.copied", stringTy, "yack_copy_string",
                      stringTy ^ " " ^ storedKey)
            else
              let
                val keyData = Str.data (cx, storedKey)
                val keyLen = Str.length (cx, storedKey)
                val keySize =
                  B.add (cx, "map.keys.keysize", "i64", keyLen, "1")
                val _ = LlvmLocal.ensureRegionFor cx (allocRegion ())
                val keyMem =
                  B.call (cx, "map.keys.keymem", "ptr",
                          "yack_string_alloc_in",
                          "ptr " ^ allocRegion () ^ ", i64 " ^ keySize)

                val _ =
                  B.callDiscard (cx, "ptr", "memcpy",
                                 "ptr " ^ keyMem ^ ", ptr " ^
                                 keyData ^ ", i64 " ^ keyLen)
                val keyEnd =
                  B.getelementptr (cx, "map.keys.keyend", "i8", keyMem,
                                   [("i64", keyLen)])
                val _ = B.store (cx, "i8", "0", keyEnd)
              in
                Str.make (cx, keyMem, keyLen, "true")
              end
          val outIndex = B.load (cx, "map.keys.outindex", "i64", outSlot)
          val destination =
            B.getelementptr (cx, "map.keys.destination",
                             storageTy Ir.TString, entries,
                             [("i64", outIndex)])
          val _ = B.store (cx, stringTy, copied, destination)
          val nextOut =
            B.add (cx, "map.keys.nextout", "i64", outIndex, "1")
          val _ = B.store (cx, "i64", nextOut, outSlot)
          val _ = B.br (cx, skipLabel)
          val _ = B.label (cx, skipLabel)
          val nextIndex =
            B.add (cx, "map.keys.nextindex", "i64", index, "1")
          val _ = B.store (cx, "i64", nextIndex, indexSlot)
          val _ = B.br (cx, loopLabel)
          val _ = B.label (cx, doneLabel)
        in
          { text = header, ty = resultTy, const = false }
        end

    in
      case (name, lowered) of
        ("map_new", _) =>
          let
            val header = allocBytes "40"
            val _ = storeField { text = header, ty = resultTy
                               , const = false } 0 "ptr" "null"
            val _ = storeField { text = header, ty = resultTy
                               , const = false } 1 "i64" "0"
            val _ = storeField { text = header, ty = resultTy
                               , const = false } 2 "i64" "0"
            val _ = storeField { text = header, ty = resultTy
                               , const = false } 3 "i64" "0"
            val _ = storeField { text = header, ty = resultTy
                               , const = false } 4 "ptr" (ownerValue ())
          in
            { text = header, ty = resultTy, const = false }
          end
      | ("map_length", [(map, _)]) =>
          let
            val length = loadField map 1 "i64"
            val result = B.trunc (cx, "map.length", "i64", length, "i32")
          in
            { text = result, ty = Ir.Int 32, const = false }
          end
      | ("map_length_borrow", [(map, _)]) =>
          let
            val length = loadField map 1 "i64"
            val result = B.trunc (cx, "map.length", "i64", length, "i32")
          in
            { text = result, ty = Ir.Int 32, const = false }
          end
      | ("map_keys", [(map, _)]) => mapKeys map
      | ("map_keys_borrow", [(map, _)]) => mapKeys map
      | ("map_has", [(map, _), (key, consume)]) =>
          let
            val slot = allocStack Ir.Bool
            val doneLabel = freshLabel "map.has.done"
            val _ =
              emitProbe
                ( map, key, false
                , fn _ =>
                    ( B.store (cx, "i1", "true", slot)
                    ; B.br (cx, doneLabel) )
                , fn _ =>
                    ( B.store (cx, "i1", "false", slot)
                    ; B.br (cx, doneLabel) )
                )
            val _ = B.label (cx, doneLabel)
            val result = B.load (cx, "map.has", "i1", slot)
            val _ = dropConsumedKey (ownerOf map, key, consume)
          in
            { text = result, ty = Ir.Bool, const = false }
          end
      | ("map_get", [(map, _), (key, consume)]) =>
          let
            val valueTy = valueTypeOf map
            val slot = allocStack valueTy
            val doneLabel = freshLabel "map.get.done"
            val _ =
              emitProbe
                ( map, key, false
                , fn entry =>
                    let val value = loadEntryValue (entry, valueTy) in
                      ( if isUnit valueTy then ()
                        else
                          B.store (cx, storageTy valueTy, #text value, slot)
                      ; B.br (cx, doneLabel) )
                    end
                , fn _ =>
                    ( if isUnit valueTy then ()
                      else
                        B.store (cx, storageTy valueTy, "zeroinitializer",
                                 slot)
                    ; B.br (cx, doneLabel) )
                )
            val _ = B.label (cx, doneLabel)
            val result =
              if isUnit valueTy then unitValue
              else
                let
                  val reg = B.load (cx, "map.get", storageTy valueTy, slot)
                in
                  { text = reg, ty = valueTy, const = false }
                end
            val _ = dropConsumedKey (ownerOf map, key, consume)
          in
            result
          end
      | ("map_get_copy_borrow", [(map, _), (key, consume)]) =>
          let
            val valueTy = valueTypeOf map
            val slot = allocStack valueTy
            val doneLabel = freshLabel "map.get.done"
            val _ =
              emitProbe
                ( map, key, false
                , fn entry =>
                    let val value = loadEntryValue (entry, valueTy) in
                      ( if isUnit valueTy then ()
                        else
                          B.store (cx, storageTy valueTy, #text value, slot)
                      ; B.br (cx, doneLabel) )
                    end
                , fn _ =>
                    ( if isUnit valueTy then ()
                      else
                        B.store (cx, storageTy valueTy, "zeroinitializer",
                                 slot)
                    ; B.br (cx, doneLabel) )
                )
            val _ = B.label (cx, doneLabel)
            val result =
              if isUnit valueTy then unitValue
              else
                let
                  val reg = B.load (cx, "map.get", storageTy valueTy, slot)
                in
                  { text = reg, ty = valueTy, const = false }
                end
            val _ = dropConsumedKey (ownerOf map, key, consume)
          in
            result
          end
      | ("map_has_borrow", [(map, _), (key, consume)]) =>
          let
            val slot = allocStack Ir.Bool
            val doneLabel = freshLabel "map.has.done"
            val _ =
              emitProbe
                ( map, key, false
                , fn _ =>
                    ( B.store (cx, "i1", "true", slot)
                    ; B.br (cx, doneLabel) )
                , fn _ =>
                    ( B.store (cx, "i1", "false", slot)
                    ; B.br (cx, doneLabel) )
                )
            val _ = B.label (cx, doneLabel)
            val result = B.load (cx, "map.has", "i1", slot)
            val _ = dropConsumedKey (ownerOf map, key, consume)
          in
            { text = result, ty = Ir.Bool, const = false }
          end
      | ("map_get_borrow", [(map, _), (key, consume)]) =>
          let
            val valueTy = valueTypeOf map
            val slot = allocStack valueTy
            val doneLabel = freshLabel "map.borrow.done"
            val _ =
              emitProbe
                ( map, key, false
                , fn entry =>
                    let val value = loadEntryValue (entry, valueTy) in
                      ( if isUnit valueTy then ()
                        else
                          B.store (cx, storageTy valueTy, #text value, slot)
                      ; B.br (cx, doneLabel) )
                    end
                , fn _ =>
                    ( if isUnit valueTy then ()
                      else
                        B.store (cx, storageTy valueTy, "zeroinitializer",
                                 slot)
                    ; B.br (cx, doneLabel) )
                )
            val _ = B.label (cx, doneLabel)
            val result =
              if isUnit valueTy then unitValue
              else if resultTy = Ir.TString orelse
                      (case resultTy of
                         Ir.TBorrow (Ir.TString, _) => true
                       | _ => false)
              then
                let
                  val reg =
                    B.load (cx, "map.borrow", storageTy valueTy, slot)
                in
                  { text = reg, ty = Ir.TString, const = false }
                end
              else if boxedBorrowType valueTy then
                let
                  val reg =
                    B.load (cx, "map.borrow", storageTy valueTy, slot)
                in
                  { text = reg, ty = resultTy, const = false }
                end
              else
                { text = slot, ty = resultTy, const = false }
            val _ = dropConsumedKey (ownerOf map, key, consume)
          in
            result
          end
      | ("map_get_borrow_view", [(map, _), (key, consume)]) =>
          let
            val valueTy = valueTypeOf map
            val slot = allocStack valueTy
            val doneLabel = freshLabel "map.borrow.done"
            val _ =
              emitProbe
                ( map, key, false
                , fn entry =>
                    let val value = loadEntryValue (entry, valueTy) in
                      ( if isUnit valueTy then ()
                        else
                          B.store (cx, storageTy valueTy, #text value, slot)
                      ; B.br (cx, doneLabel) )
                    end
                , fn _ =>
                    ( if isUnit valueTy then ()
                      else
                        B.store (cx, storageTy valueTy, "zeroinitializer",
                                 slot)
                    ; B.br (cx, doneLabel) )
                )
            val _ = B.label (cx, doneLabel)
            val result =
              if isUnit valueTy then unitValue
              else if resultTy = Ir.TString orelse
                      (case resultTy of
                         Ir.TBorrow (Ir.TString, _) => true
                       | _ => false)
              then
                let
                  val reg =
                    B.load (cx, "map.borrow", storageTy valueTy, slot)
                in
                  { text = reg, ty = Ir.TString, const = false }
                end
              else if boxedBorrowType valueTy then
                let
                  val reg =
                    B.load (cx, "map.borrow", storageTy valueTy, slot)
                in
                  { text = reg, ty = resultTy, const = false }
                end
              else
                { text = slot, ty = resultTy, const = false }
            val _ = dropConsumedKey (ownerOf map, key, consume)
          in
            result
          end
      | ("map_remove", [(map, _), (key, consume)]) =>
          let
            val valueTy = valueTypeOf map
            val lengthPointer = fieldPointer map 1
            val doneLabel = freshLabel "map.remove.done"
            val _ =
              emitProbe
                ( map, key, false
                , fn entry =>
                    let
                      val storedKey = loadEntryKey (entry, valueTy)
                      val storedValue = loadEntryValue (entry, valueTy)
                      val _ = dropKey (ownerOf map, storedKey)
                      val _ = dropReplacedValue (ownerOf map, storedValue, valueTy)
                      val _ = storeEntryState (entry, valueTy, 2)
                      val length =
                        B.load (cx, "map.remove.len", "i64", lengthPointer)
                      val nextLength =
                        B.sub (cx, "map.remove.next", "i64", length, "1")
                      val _ = B.store (cx, "i64", nextLength, lengthPointer)
                    in
                      B.br (cx, doneLabel)
                    end
                , fn _ => B.br (cx, doneLabel) )
            val _ = B.label (cx, doneLabel)
            val _ = dropConsumedKey (ownerOf map, key, consume)
          in
            unitValue
          end
      | ("map_set", [(map, _), (key, _), (value, _)]) =>
          let
            val valueTy = valueTypeOf map
            val doneLabel = freshLabel "map.set.done"
            val afterGrow = freshLabel "map.set.aftergrow"
            val growLabel = freshLabel "map.set.grow"
            val capacity = loadField map 3 "i64"
            val filled = loadField map 2 "i64"
            val isZero =
              B.icmp (cx, "map.set.zero", "eq", "i64", capacity, "0")
            val increased =
              B.add (cx, "map.set.increased", "i64", filled, "1")
            val doubled =
              B.mul (cx, "map.set.doubled", "i64", increased, "2")
            val full =
              B.icmp (cx, "map.set.full", "sge", "i64", doubled, capacity)
            val needGrow =
              B.orb (cx, "map.set.needgrow", "i1", isZero, full)
            val _ = B.condBr (cx, needGrow, growLabel, afterGrow)
            val _ = B.label (cx, growLabel)
            val _ = emitGrow (map, valueTy)
            val _ = B.br (cx, afterGrow)
            val _ = B.label (cx, afterGrow)
            val lengthPointer = fieldPointer map 1
            val filledPointer = fieldPointer map 2
            val _ =
              emitProbe
                ( map, key, true
                , fn entry =>
                    let
                      val previous = loadEntryValue (entry, valueTy)
                      val _ = dropKey (ownerOf map, #text key)
                      val _ = dropReplacedValue (ownerOf map, previous, valueTy)
                      val _ = storeEntryValue (entry, valueTy, value)
                    in
                      B.br (cx, doneLabel)
                    end
                , fn entry =>
                    let
                      val _ = storeEntryState (entry, valueTy, 1)
                      val _ = storeEntryKey (entry, valueTy, #text key)
                      val _ = storeEntryValue (entry, valueTy, value)
                      val length =
                        B.load (cx, "map.set.len", "i64", lengthPointer)
                      val nextLength =
                        B.add (cx, "map.set.nextlen", "i64", length, "1")
                      val _ = B.store (cx, "i64", nextLength, lengthPointer)
                      val filledNow =
                        B.load (cx, "map.set.filled", "i64", filledPointer)
                      val nextFilled =
                        B.add (cx, "map.set.nextfilled", "i64", filledNow, "1")
                      val _ = B.store (cx, "i64", nextFilled, filledPointer)
                    in
                      B.br (cx, doneLabel)
                    end
                )
            val _ = B.label (cx, doneLabel)
          in
            unitValue
          end
      | _ => unitValue
    end

end
