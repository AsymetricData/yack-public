structure LlvmRoot =
struct
  open LlvmTypes
  structure B = LlvmBuild

  fun mayContainString (cx : LlvmCtx.t) (ty : Ir.ty) =
    case ty of
      Ir.TString => true
    | Ir.TTuple types => List.exists (mayContainString cx) types
    | Ir.TRecord (fields, _) =>
        List.exists (fn (_, fieldTy) => mayContainString cx fieldTy) fields
    | Ir.TArray elementTy => mayContainString cx elementTy
    | Ir.TMap _ => true
    | Ir.TData (dataName, _, _) =>
        if InlineData.isInline dataName then
          List.exists (fn payload => not (LlvmValue.scalarTy cx payload))
            (LlvmValue.inlinePayloadTypes cx dataName)
        else true
    | _ => false

  fun rootString (cx : LlvmCtx.t) (value : value) =
    let

      val function =
        if (#stackMode cx) andalso !(#inPromotion cx) then "yack_string_promote"
        else "yack_string_root"
      val reg =
        B.call (cx, "str.root", stringTy, function, typed value)
    in
      { text = reg, ty = Ir.TString, const = false }
    end

  fun enterStoreRoot (cx : LlvmCtx.t) () =
    let
      val old =
        B.loadAligned (cx, "store.root.old", "i64", "@yack_store_root", "8")
      val next = B.add (cx, "store.root.next", "i64", old, "1")
    in
      ( B.storeAligned (cx, "i64", next, "@yack_store_root", "8")
      )
    end

  fun leaveStoreRoot (cx : LlvmCtx.t) () =
    let
      val old =
        B.loadAligned (cx, "store.root.old", "i64", "@yack_store_root", "8")
      val next = B.sub (cx, "store.root.next", "i64", old, "1")
    in
      ( B.storeAligned (cx, "i64", next, "@yack_store_root", "8")
      )
    end

  fun withRootRegion (cx : LlvmCtx.t) (f : unit -> 'a) : 'a =
    if not (!(#inPromotion cx)) then f ()
    else
      let
        val previousRegion = !(#currentRegionArg cx)
        val previousDest = !(#currentDestArg cx)
        val _ =
          ( (#currentRegionArg cx) := "@yack_root_region"
          ; (#currentDestArg cx) := "@yack_root_region" )
        val result = f ()
        val _ =
          ( (#currentRegionArg cx) := previousRegion
          ; (#currentDestArg cx) := previousDest )
      in
        result
      end

  fun normaliseWith (cx : LlvmCtx.t)
      (stringValue, dataValue, value : value, ty : Ir.ty) =
    let
      val copyContainer =
        (#stackMode cx) andalso
        (case ty of
           Ir.TArray _ => true
         | Ir.TMap _ => true
         | _ => false)
    in
      if not (mayContainString cx ty) andalso not copyContainer then value
      else
        case ty of
          Ir.TString => stringValue value
        | Ir.TData (dataName, _, _) => dataValue (dataName, value)
        | Ir.TArray elementTy =>

            if (#stackMode cx) then rootArrayStack cx (value, elementTy)
            else value
        | Ir.TMap valueTy =>
            if (#stackMode cx) then rootMapStack cx (value, valueTy)
            else value
        | Ir.TTuple types =>
            let
              val structTy = llvmTy ty
              fun field (index, fieldTy) =
                let
                  val reg =
                    B.extractvalue (cx, "root.field", structTy, #text value,
                                    index)
                in
                  normaliseWith cx
                    ( stringValue
                    , dataValue
                    , { text = reg, ty = fieldTy, const = false }
                    , fieldTy
                    )
                end
            in

              withRootRegion cx
                (fn () =>
                    LlvmValue.lowerTuple cx
                      ( ListPair.map field
                          (List.tabulate (List.length types, fn i => i), types)
                      , ty
                      ))
            end
        | Ir.TRecord (fields, _) =>
            let
              val structTy = llvmTy ty
              fun field (index, (name, fieldTy)) =
                let
                  val reg =
                    B.extractvalue (cx, "root.field", structTy, #text value,
                                    index)
                in
                  ( name
                  , normaliseWith cx
                      ( stringValue
                      , dataValue
                      , { text = reg, ty = fieldTy, const = false }
                      , fieldTy
                      )
                  )
                end
            in
              withRootRegion cx
                (fn () =>
                    LlvmValue.lowerRecord cx
                      ( ListPair.map field
                          ( List.tabulate (List.length fields, fn i => i)
                          , fields
                          )
                      , ty
                      ))
            end
        | _ => value
    end

  and rootValue (cx : LlvmCtx.t) (value : value, ty : Ir.ty) =
    normaliseWith cx (rootString cx, rootData cx, value, ty)

  and rootData (cx : LlvmCtx.t) (dataName : string, value : value) =
    let

      val resultTy =
        if InlineData.isInline dataName then llvmTy (#ty value) else "ptr"
      val reg =
        B.call (cx, "root.data", resultTy, "yack_root_" ^ dataName,
                dataParam (dataName, #text value))
    in
      { text = reg, ty = #ty value, const = false }
    end

  and storeValueIn (cx : LlvmCtx.t)
      (region : string, value : value, ty : Ir.ty) =
    normaliseWith cx
      ( (fn item => storeString cx (region, item))
      , (fn (dataName, item) => storeData cx (region, dataName, item))
      , value
      , ty
      )

  and storeData (cx : LlvmCtx.t)
      (region : string, dataName : string, value : value) =
    if not (#stackMode cx) then rootData cx (dataName, value)
    else
      let
        val resultTy =
          if InlineData.isInline dataName then llvmTy (#ty value) else "ptr"
        val reg =
          B.call (cx, "store.data", resultTy, "yack_store_" ^ dataName,
                  "ptr " ^ region ^ ", " ^
                  dataParam (dataName, #text value))
      in
        { text = reg, ty = #ty value, const = false }
      end

  and storeValue (cx : LlvmCtx.t)
      (owner : string, value : value, ty : Ir.ty) =

    let
      val target =
        if not (#stackMode cx) orelse List.null (!(#arenaMarks cx)) then owner
        else
          let
            val same =
              B.icmp (cx, "store.ownerself", "eq", "ptr", owner,
                      !(#currentRegionArg cx))
            val chosen =
              B.select (cx, "store.ownertarget", same, "ptr",
                        "@yack_root_region", owner)
          in
            chosen
          end
    in
      storeValueIn cx (target, value, ty)
    end

  and storeString (cx : LlvmCtx.t) (owner : string, value : value) =
    if not (#stackMode cx) then rootString cx value
    else
      let
        val reg =
          B.call (cx, "str.store", stringTy, "yack_string_store",
                  "ptr " ^ owner ^ ", " ^ typed value)
      in
        { text = reg, ty = Ir.TString, const = false }
      end

  and keepOuterContainer (cx : LlvmCtx.t)
      (prefix : string, header : string, inScratch : string) : string =
    if not (!(#inPromotion cx)) then "false"
    else
      case !(#arenaMarks cx) of
        [] => "false"
      | (markSlot, _, _) :: _ =>
          let
            val arenaMark =
              B.load (cx, prefix ^ ".arenamark", "i64", markSlot)
            val bornInArena =
              B.call (cx, prefix ^ ".borninarena", "i1",
                      "yack_arena_allocated_after",
                      "ptr " ^ !(#promotionRegion cx) ^ ", ptr " ^ header ^
                      ", i64 " ^ arenaMark)
            val arenaCopy =
              B.orb (cx, prefix ^ ".arenacopy", "i1", inScratch, bornInArena)
          in B.xorb (cx, prefix ^ ".outer", "i1", arenaCopy, "true")
          end

  and rootArrayInPlace (cx : LlvmCtx.t) (value : value, elementTy : Ir.ty) =
    let
      val header = #text value
      val headerTy = "{ ptr, i64, i64, ptr }"
      val idxSlot = LlvmLocal.allocStack cx (Ir.Int 64)
      val loopInit = LlvmEmit.freshLabel cx "root.arr.init"
      val loopCond = LlvmEmit.freshLabel cx "root.arr.cond"
      val loopBody = LlvmEmit.freshLabel cx "root.arr.body"
      val loopDone = LlvmEmit.freshLabel cx "root.arr.done"
      val elemStorage = storageTy elementTy
      val isNull = B.icmp (cx, "root.arr.null", "eq", "ptr", header, "null")
      val _ = B.condBr (cx, isNull, loopDone, loopInit)
      val _ = B.label (cx, loopInit)
      val dataPtr =
        B.getelementptr (cx, "root.arr.datap", headerTy, header,
                         [("i32", "0"), ("i32", "0")])
      val lenPtr =
        B.getelementptr (cx, "root.arr.lenp", headerTy, header,
                         [("i32", "0"), ("i32", "1")])
      val data = B.load (cx, "root.arr.data", "ptr", dataPtr)
      val len = B.load (cx, "root.arr.len", "i64", lenPtr)
      val _ = B.store (cx, "i64", "0", idxSlot)
      val _ = B.br (cx, loopCond)
      val _ = B.label (cx, loopCond)
      val idx = B.load (cx, "root.arr.idx", "i64", idxSlot)
      val more = B.icmp (cx, "root.arr.more", "slt", "i64", idx, len)
      val _ = B.condBr (cx, more, loopBody, loopDone)
      val _ = B.label (cx, loopBody)
      val elemPtr =
        B.getelementptr (cx, "root.arr.elemp", elemStorage, data, [("i64", idx)])
      val elem = B.load (cx, "root.arr.elem", elemStorage, elemPtr)
      val rooted =
        rootValue cx
          ({ text = elem, ty = elementTy, const = false }, elementTy)
      val _ =
        B.store (cx, elemStorage,
                 #text (LlvmValue.coerce cx (rooted, elementTy)), elemPtr)
      val nextIdx = B.add (cx, "root.arr.next", "i64", idx, "1")
      val _ = B.store (cx, "i64", nextIdx, idxSlot)
      val _ = B.br (cx, loopCond)
      val _ = B.label (cx, loopDone)
    in
      value
    end

  and rootArrayStack (cx : LlvmCtx.t) (value : value, elementTy : Ir.ty) =
    let
      val header = #text value
      val outSlot = LlvmLocal.allocStack cx (Ir.TArray elementTy)
      val checkRoot = LlvmEmit.freshLabel cx "root.arr.checkroot"
      val rootLabel = LlvmEmit.freshLabel cx "root.arr.root"
      val initLabel = LlvmEmit.freshLabel cx "root.arr.init"
      val loopCond = LlvmEmit.freshLabel cx "root.arr.cond"
      val loopBody = LlvmEmit.freshLabel cx "root.arr.body"
      val loopDone = LlvmEmit.freshLabel cx "root.arr.loopdone"
      val doneLabel = LlvmEmit.freshLabel cx "root.arr.done"
      val idxSlot = LlvmLocal.allocStack cx (Ir.Int 64)
      val elemStorage = storageTy elementTy
      val headerTy = "{ ptr, i64, i64, ptr }"
      val _ = B.store (cx, "ptr", header, outSlot)
      val isNull = B.icmp (cx, "root.arr.null", "eq", "ptr", header, "null")
      val ownerPtr =
        B.getelementptr (cx, "root.arr.ownerp", headerTy, header,
                         [("i32", "0"), ("i32", "3")])
      val owner = B.load (cx, "root.arr.owner", "ptr", ownerPtr)
      val inScratch =
        B.call (cx, "root.arr.inscratch", "i1", "yack_scratch_owns",
                "ptr " ^ header)
      val notScratch =
        B.xorb (cx, "root.arr.notscratch", "i1", inScratch, "true")
      val ownerIsRoot =
        B.icmp (cx, "root.arr.ownerisroot", "eq", "ptr", owner,
                "@yack_root_region")
      val isRoot =
        B.andb (cx, "root.arr.isroot", "i1", ownerIsRoot, notScratch)
      val promoteOuter =
        keepOuterContainer cx ("root.arr", header, inScratch)
      val keep = B.orb (cx, "root.arr.keep", "i1", isRoot, promoteOuter)
      val _ = B.condBr (cx, isNull, doneLabel, checkRoot)
      val _ = B.label (cx, checkRoot)
      val _ = B.condBr (cx, keep, rootLabel, initLabel)
      val _ = B.label (cx, rootLabel)
      val rootedInPlace = rootArrayInPlace cx (value, elementTy)
      val _ = B.store (cx, "ptr", #text rootedInPlace, outSlot)
      val _ = B.br (cx, doneLabel)
      val _ = B.label (cx, initLabel)
      val dataPtr =
        B.getelementptr (cx, "root.arr.datap", headerTy, header,
                         [("i32", "0"), ("i32", "0")])
      val lenPtr =
        B.getelementptr (cx, "root.arr.lenp", headerTy, header,
                         [("i32", "0"), ("i32", "1")])
      val data = B.load (cx, "root.arr.data", "ptr", dataPtr)
      val len = B.load (cx, "root.arr.len", "i64", lenPtr)
      val elemSize =
        B.ptrtoint (cx, "root.arr.esize", "ptr",
                    "getelementptr (" ^ elemStorage ^ ", ptr null, i32 1)",
                    "i64")
      val bytes = B.mul (cx, "root.arr.bytes", "i64", len, elemSize)
      val newData =
        B.call (cx, "root.arr.newdata", "ptr", "yack_root_alloc",
                "i64 " ^ bytes)
      val newHeader =
        B.call (cx, "root.arr.newheader", "ptr", "yack_root_alloc", "i64 32")
      val _ = B.store (cx, "i64", "0", idxSlot)
      val _ = B.br (cx, loopCond)
      val _ = B.label (cx, loopCond)
      val idx = B.load (cx, "root.arr.idx", "i64", idxSlot)
      val more = B.icmp (cx, "root.arr.more", "slt", "i64", idx, len)
      val _ = B.condBr (cx, more, loopBody, loopDone)
      val _ = B.label (cx, loopBody)
      val elemPtr =
        B.getelementptr (cx, "root.arr.elemp", elemStorage, data, [("i64", idx)])
      val elem = B.load (cx, "root.arr.elem", elemStorage, elemPtr)
      val rooted =
        rootValue cx ({ text = elem, ty = elementTy, const = false },
                   elementTy)
      val newElemPtr =
        B.getelementptr (cx, "root.arr.newelemp", elemStorage, newData,
                         [("i64", idx)])
      val _ =
        B.store (cx, elemStorage,
                 #text (LlvmValue.coerce cx (rooted, elementTy)), newElemPtr)
      val nextIdx = B.add (cx, "root.arr.next", "i64", idx, "1")
      val _ = B.store (cx, "i64", nextIdx, idxSlot)
      val _ = B.br (cx, loopCond)
      val _ = B.label (cx, loopDone)
      val newDataPtr =
        B.getelementptr (cx, "root.arr.newdatap", headerTy, newHeader,
                         [("i32", "0"), ("i32", "0")])
      val _ = B.store (cx, "ptr", newData, newDataPtr)
      val newLenPtr =
        B.getelementptr (cx, "root.arr.newlenp", headerTy, newHeader,
                         [("i32", "0"), ("i32", "1")])
      val _ = B.store (cx, "i64", len, newLenPtr)
      val newCapPtr =
        B.getelementptr (cx, "root.arr.newcapp", headerTy, newHeader,
                         [("i32", "0"), ("i32", "2")])
      val _ = B.store (cx, "i64", len, newCapPtr)
      val newOwnerPtr =
        B.getelementptr (cx, "root.arr.newownerp", headerTy, newHeader,
                         [("i32", "0"), ("i32", "3")])
      val _ = B.store (cx, "ptr", "@yack_root_region", newOwnerPtr)
      val _ = B.store (cx, "ptr", newHeader, outSlot)
      val _ = B.br (cx, doneLabel)
      val _ = B.label (cx, doneLabel)
      val out = B.load (cx, "root.arr.out", "ptr", outSlot)
    in
      { text = out, ty = Ir.TArray elementTy, const = false }
    end

  and rootMapStack (cx : LlvmCtx.t) (value : value, valueTy : Ir.ty) =
    let
      val header = #text value
      val outSlot = LlvmLocal.allocStack cx (Ir.TMap valueTy)
      val headerTy = "{ ptr, i64, i64, i64, ptr }"
      val entryTy = ("{ i32, " ^ LlvmTypes.stringTy ^ ", ") ^ storageTy valueTy ^ " }"
      val initLabel = LlvmEmit.freshLabel cx "root.map.init"
      val loopCond = LlvmEmit.freshLabel cx "root.map.cond"
      val loopBody = LlvmEmit.freshLabel cx "root.map.body"
      val copyLabel = LlvmEmit.freshLabel cx "root.map.copy"
      val skipLabel = LlvmEmit.freshLabel cx "root.map.skip"
      val loopDone = LlvmEmit.freshLabel cx "root.map.loopdone"
      val doneLabel = LlvmEmit.freshLabel cx "root.map.done"
      val idxSlot = LlvmLocal.allocStack cx (Ir.Int 64)
      val _ = B.store (cx, "ptr", header, outSlot)
      val isNull = B.icmp (cx, "root.map.null", "eq", "ptr", header, "null")
      val ownerPtr =
        B.getelementptr (cx, "root.map.ownerp", headerTy, header,
                         [("i32", "0"), ("i32", "4")])
      val owner = B.load (cx, "root.map.owner", "ptr", ownerPtr)
      val inScratch =
        B.call (cx, "root.map.inscratch", "i1", "yack_scratch_owns",
                "ptr " ^ header)
      val notScratch =
        B.xorb (cx, "root.map.notscratch", "i1", inScratch, "true")
      val ownerIsRoot =
        B.icmp (cx, "root.map.ownerisroot", "eq", "ptr", owner,
                "@yack_root_region")
      val isRoot =
        B.andb (cx, "root.map.isroot", "i1", ownerIsRoot, notScratch)
      val promoteOuter =
        keepOuterContainer cx ("root.map", header, inScratch)
      val keep = B.orb (cx, "root.map.keep", "i1", isRoot, promoteOuter)
      val skip = B.orb (cx, "root.map.skip", "i1", isNull, keep)
      val _ = B.condBr (cx, skip, doneLabel, initLabel)
      val _ = B.label (cx, initLabel)
      val dataPtr =
        B.getelementptr (cx, "root.map.datap", headerTy, header,
                         [("i32", "0"), ("i32", "0")])
      val lenPtr =
        B.getelementptr (cx, "root.map.lenp", headerTy, header,
                         [("i32", "0"), ("i32", "1")])
      val filledPtr =
        B.getelementptr (cx, "root.map.filledp", headerTy, header,
                         [("i32", "0"), ("i32", "2")])
      val capPtr =
        B.getelementptr (cx, "root.map.capp", headerTy, header,
                         [("i32", "0"), ("i32", "3")])
      val data = B.load (cx, "root.map.data", "ptr", dataPtr)
      val len = B.load (cx, "root.map.len", "i64", lenPtr)
      val filled = B.load (cx, "root.map.filled", "i64", filledPtr)
      val cap = B.load (cx, "root.map.cap", "i64", capPtr)
      val entrySize =
        B.ptrtoint (cx, "root.map.entrysize", "ptr",
                    "getelementptr (" ^ entryTy ^ ", ptr null, i32 1)",
                    "i64")
      val bytes = B.mul (cx, "root.map.bytes", "i64", cap, entrySize)
      val newData =
        B.call (cx, "root.map.newdata", "ptr", "yack_root_alloc",
                "i64 " ^ bytes)
      val newHeader =
        B.call (cx, "root.map.newheader", "ptr", "yack_root_alloc", "i64 40")
      val _ = B.store (cx, "i64", "0", idxSlot)
      val _ = B.br (cx, loopCond)
      val _ = B.label (cx, loopCond)
      val idx = B.load (cx, "root.map.idx", "i64", idxSlot)
      val more = B.icmp (cx, "root.map.more", "ult", "i64", idx, cap)
      val _ = B.condBr (cx, more, loopBody, loopDone)
      val _ = B.label (cx, loopBody)
      val entry =
        B.getelementptr (cx, "root.map.entry", entryTy, data, [("i64", idx)])
      val state = B.load (cx, "root.map.state", "i32", entry)
      val used = B.icmp (cx, "root.map.used", "eq", "i32", state, "1")
      val _ = B.condBr (cx, used, copyLabel, skipLabel)
      val _ = B.label (cx, copyLabel)
      val keyPtr =
        B.getelementptr (cx, "root.map.keyp", entryTy, entry,
                         [("i32", "0"), ("i32", "1")])
      val key = B.load (cx, "root.map.key", stringTy, keyPtr)
      val rootedKey =
        B.call (cx, "root.map.rootedkey", stringTy, "yack_string_root",
                stringTy ^ " " ^ key)
      val valuePtr =
        B.getelementptr (cx, "root.map.valuep", entryTy, entry,
                         [("i32", "0"), ("i32", "2")])
      val element =
        B.load (cx, "root.map.value", storageTy valueTy, valuePtr)
      val rootedValue =
        rootValue cx ({ text = element, ty = valueTy, const = false },
                   valueTy)
      val newEntry =
        B.getelementptr (cx, "root.map.newentry", entryTy, newData,
                         [("i64", idx)])
      val _ = B.store (cx, "i32", "1", newEntry)
      val newKeyPtr =
        B.getelementptr (cx, "root.map.newkeyp", entryTy, newEntry,
                         [("i32", "0"), ("i32", "1")])
      val _ = B.store (cx, stringTy, rootedKey, newKeyPtr)
      val newValuePtr =
        B.getelementptr (cx, "root.map.newvaluep", entryTy, newEntry,
                         [("i32", "0"), ("i32", "2")])
      val _ =
        B.store (cx, storageTy valueTy,
                 #text (LlvmValue.coerce cx (rootedValue, valueTy)),
                 newValuePtr)
      val _ = B.br (cx, skipLabel)
      val _ = B.label (cx, skipLabel)
      val nextIdx = B.add (cx, "root.map.next", "i64", idx, "1")
      val _ = B.store (cx, "i64", nextIdx, idxSlot)
      val _ = B.br (cx, loopCond)
      val _ = B.label (cx, loopDone)
      val newDataPtr =
        B.getelementptr (cx, "root.map.newdatap", headerTy, newHeader,
                         [("i32", "0"), ("i32", "0")])
      val _ = B.store (cx, "ptr", newData, newDataPtr)
      val newLenPtr =
        B.getelementptr (cx, "root.map.newlenp", headerTy, newHeader,
                         [("i32", "0"), ("i32", "1")])
      val _ = B.store (cx, "i64", len, newLenPtr)
      val newFilledPtr =
        B.getelementptr (cx, "root.map.newfilledp", headerTy, newHeader,
                         [("i32", "0"), ("i32", "2")])
      val _ = B.store (cx, "i64", filled, newFilledPtr)
      val newCapPtr =
        B.getelementptr (cx, "root.map.newcapp", headerTy, newHeader,
                         [("i32", "0"), ("i32", "3")])
      val _ = B.store (cx, "i64", cap, newCapPtr)
      val newOwnerPtr =
        B.getelementptr (cx, "root.map.newownerp", headerTy, newHeader,
                         [("i32", "0"), ("i32", "4")])
      val _ = B.store (cx, "ptr", "@yack_root_region", newOwnerPtr)
      val _ = B.store (cx, "ptr", newHeader, outSlot)
      val _ = B.br (cx, doneLabel)
      val _ = B.label (cx, doneLabel)
      val out = B.load (cx, "root.map.out", "ptr", outSlot)
    in
      { text = out, ty = Ir.TMap valueTy, const = false }
    end

  fun leaveArena (cx : LlvmCtx.t) () =
    case !(#arenaDirty cx) of
      [] => ()
    | dirty :: rest =>
        ( (#arenaDirty cx) := rest
        ; List.app
            (fn (dirtyValue, dirtyTy) =>
              ignore (rootValue cx (dirtyValue, dirtyTy)))
            (List.rev (!dirty))
        )

end
