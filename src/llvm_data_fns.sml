structure LlvmDataFns =
struct
  open LlvmTypes
  structure B = LlvmBuild

  fun storeOperand (value : value) =
    if isUnit (#ty value) then ("i8", "0")
    else (llvmTy (#ty value), #text value)

fun inlinePayloads (definition : Ir.dataDef) =
  let
    fun loop (_, _, [], acc) = List.rev acc
      | loop (tag, payloadField, (_, NONE) :: rest, acc) =
          loop (tag + 1, payloadField, rest, acc)
      | loop (tag, payloadField, (_, SOME ty) :: rest, acc) =
          loop (tag + 1, payloadField + 1, rest,
                (tag, payloadField, ty) :: acc)
  in
    loop (0, 2, #constructors definition, [])
  end

fun generateInlineDrop (cx : LlvmCtx.t) (owner : bool) (definition : Ir.dataDef) =
  let
    val freshLabel = LlvmEmit.freshLabel cx
    val dropValue = LlvmDrop.dropValue cx
    val dataName = #name definition

    val _ = (#entryAllocas cx) := []
    val structTy = LlvmData.dataStructTy definition
    val first = "%first"
    val payloads = inlinePayloads definition
    fun ownerValue (value : value, ty : Ir.ty) =
      case ty of
        Ir.TString =>
          B.callVoid (cx, "yack_owner_recycle_string",
                      "ptr %region, " ^ stringTy ^ " " ^ #text value)
      | Ir.TData (name, _, _) =>
          B.callVoid (cx, "yack_owner_drop_" ^ name,
                      "ptr %region, " ^ dataParam (name, #text value))
      | Ir.TTuple types => ownerFields (value, ty, types)
      | Ir.TRecord (recordFields, _) =>
          ownerFields (value, ty, List.map #2 recordFields)
      | _ => ()
    and ownerFields (value : value, ty : Ir.ty, types) =
      List.app
        (fn (index, fieldTy) =>
           let
             val reg =
               B.extractvalue (cx, "odrop.field", llvmTy ty, #text value,
                               index)
           in
             ownerValue ({ text = reg, ty = fieldTy, const = false }, fieldTy)
           end)
        (ListPair.zip (List.tabulate (List.length types, fn i => i), types))
    val header =
      if owner then
        "define void @yack_owner_drop_" ^ dataName ^ "(ptr %region, " ^
        structTy ^ " " ^ first ^ ") {"
      else
        "define void @yack_drop_" ^ dataName ^ "(" ^ structTy ^ " " ^
        first ^ ") {"
    val doneLabel = freshLabel "drop.done"
    val labels = List.map (fn _ => freshLabel "drop.case") payloads

    val _ = B.raw (cx, header)
    val _ = B.label (cx, "entry")
    val tag = B.extractvalue (cx, "drop.tag", structTy, first, 0)
    val cases =
      ListPair.map
        (fn ((t, _, _), label) => ("i32 " ^ Int.toString t, label))
        (payloads, labels)
    val _ = B.switch (cx, "i32", tag, doneLabel, cases)
    val _ =
      List.app
        (fn ((_, payloadField, ty), label) =>
           let
             val _ = B.label (cx, label)
             val reg =
               B.extractvalue (cx, "drop.payload", structTy, first,
                               payloadField)
           in
             ( if owner then
                 ownerValue ({ text = reg, ty = ty, const = false }, ty)
               else
                 dropValue ({ text = reg, ty = ty, const = false }, ty)
             ; B.br (cx, doneLabel) )
           end)
        (ListPair.zip (payloads, labels))
    val _ = B.label (cx, doneLabel)
    val _ = B.retVoid cx

    val _ = B.raw (cx, "}")
  in
    LlvmEmit.flushEntryAllocas cx
  end

fun generateInlineTransform
      (cx : LlvmCtx.t)
      (kind : string, leading : string option, transform : value * Ir.ty -> value)
      (definition : Ir.dataDef) =
  let
    val freshLabel = LlvmEmit.freshLabel cx
    val dataName = #name definition
    val structTy = LlvmData.dataStructTy definition
    val source = "%source"

    val _ = (#entryAllocas cx) := []
    val payloads = inlinePayloads definition
    val doneLabel = freshLabel (kind ^ ".done")
    val labels = List.map (fn _ => freshLabel (kind ^ ".case")) payloads

    val _ =
      B.raw (cx, "define " ^ structTy ^ " @yack_" ^ kind ^ "_" ^ dataName ^
                 "(" ^
                 (case leading of SOME param => param ^ ", " | NONE => "") ^
                 structTy ^ " " ^ source ^ ") {")
    val _ = B.label (cx, "entry")
    val out = B.alloca (cx, "out", structTy)
    val _ = B.store (cx, structTy, source, out)
    val tag = B.extractvalue (cx, "tag", structTy, source, 0)
    val cases =
      ListPair.map
        (fn ((t, _, _), label) => ("i32 " ^ Int.toString t, label))
        (payloads, labels)
    val _ = B.switch (cx, "i32", tag, doneLabel, cases)
    val _ =
      List.app
        (fn ((_, payloadField, ty), label) =>
           let
             val _ = B.label (cx, label)
             val reg =
               B.extractvalue (cx, kind ^ ".payload", structTy, source,
                               payloadField)
             val moved = transform ({ text = reg, ty = ty, const = false }, ty)
             val (operandTy, operandText) = storeOperand moved
             val next =
               B.insertvalue (cx, kind ^ ".value", structTy, source,
                              operandTy, operandText, payloadField)
           in
             B.store (cx, structTy, next, out);
             B.br (cx, doneLabel)
           end)
        (ListPair.zip (payloads, labels))
    val _ = B.label (cx, doneLabel)
    val result = B.load (cx, kind ^ ".result", structTy, out)
    val _ = B.ret (cx, structTy, result)

    val _ = B.raw (cx, "}")
  in
    LlvmEmit.flushEntryAllocas cx
  end

fun generateDropFunctionWith (cx : LlvmCtx.t) (owner : bool) (definition : Ir.dataDef) =
  let
    val fresh = LlvmEmit.fresh cx
    val freshLabel = LlvmEmit.freshLabel cx
    val dropValue = LlvmDrop.dropValue cx
    val dropValueSkipping = LlvmDrop.dropValueSkipping cx
    val preludeOptionNames = LlvmData.preludeOptionNames (#datatypes cx)
    val stackMode = #stackMode cx

    val _ = (#entryAllocas cx) := []
  in
  if InlineData.isInline (#name definition) then
    generateInlineDrop cx owner definition
  else
  let
    val dataName = #name definition
    val first = "%first"

    fun defineHeader () =
      if owner then
        B.raw (cx, "define void @yack_owner_drop_" ^ dataName ^
                   "(ptr %region, ptr " ^ first ^ ") {")
      else
        B.raw (cx, "define void @yack_drop_" ^ dataName ^ "(ptr " ^ first ^ ") {")
    fun freeNode (nodeReg, typeName) =
      if owner then
        B.callVoid (cx, "yack_owner_recycle_block",
                    "ptr %region, ptr " ^ nodeReg ^ ", " ^ B.typeSizeConst typeName)
      else if stackMode then

        B.callVoid (cx, "yack_owner_recycle_block",
                    "ptr @yack_root_region, ptr " ^ nodeReg ^ ", " ^
                    B.typeSizeConst typeName)
      else

        B.freeCell (cx, typeName, nodeReg)

    fun ownerDropValue (value, ty) = ownerDropSkipping (value, ty, [])
    and ownerDropSkipping (value, ty, skip) =
      let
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
        fun fields types =
          let
            fun loop (index, remaining) =
              case remaining of
                [] => ()
              | fieldTy :: rest =>
                  ( if skippedWhole index then ()
                    else
                      let
                        val reg =
                          B.extractvalue (cx, "odrop.field", llvmTy ty,
                                          #text value, index)
                      in
                        ownerDropSkipping
                          ({ text = reg, ty = fieldTy, const = false },
                           fieldTy, subPaths index)
                      end
                  ; loop (index + 1, rest) )
          in
            loop (0, types)
          end
      in
        case ty of
          Ir.TString =>
            B.callVoid (cx, "yack_owner_recycle_string",
                        "ptr %region, " ^ stringTy ^ " " ^ #text value)
        | Ir.TData (name, _, _) =>
            if List.null skip then
              B.callVoid (cx, "yack_owner_drop_" ^ name,
                          "ptr %region, " ^ dataParam (name, #text value))
            else ()
        | Ir.TTuple types => fields types
        | Ir.TRecord (recordFields, _) => fields (List.map #2 recordFields)
        | _ => ()
      end
    fun dropField (value, ty) =

      if not (LlvmDrop.needsDrop ty) then ()
      else if owner then ownerDropValue (value, ty) else dropValue (value, ty)
    fun dropFieldSkipping (value, ty, skip) =
      if not (LlvmDrop.needsDrop ty) then ()
      else if owner then ownerDropSkipping (value, ty, skip)
      else dropValueSkipping (value, ty, skip)
    val node = "%node"
    val loopLabel = freshLabel "drop.loop"
    val bodyLabel = freshLabel "drop.body"
    val doneLabel = freshLabel "drop.done"
    val freeLabel = freshLabel "drop.free"
    val nextLabel = freshLabel "drop.next"
    val next = fresh "drop.nextnode"
    val stackSave = fresh "drop.stacksave"

    datatype keepPath =
        DirectPath of int list
      | OptionPath of int list * string list

    fun selfPaths ty =
      case ty of
        Ir.TData (name, _, _) =>
          if name = dataName then [DirectPath []] else []
      | Ir.TTuple types => indexedPaths selfPaths types
      | Ir.TRecord (fields, _) =>
          indexedPaths selfPaths (List.map #2 fields)
      | _ => []
    and indexedPaths pathsOf types =
      List.concat
        (List.tabulate
           (List.length types,
            fn index =>
              List.map (fn path => prepend index path)
                (pathsOf (List.nth (types, index)))))
    and prepend index path =
      case path of
        DirectPath rest => DirectPath (index :: rest)
      | OptionPath (rest, optionNames) =>
          OptionPath (index :: rest, optionNames)

    fun isOptionData name = StringSet.member (preludeOptionNames, name)

    fun optionChainToSelf ty =
      case ty of
        Ir.TData (name, [inner], _) =>
          if isOptionData name then
            (case inner of
               Ir.TData (innerName, _, _) =>
                 if innerName = dataName then
                   SOME [name]
                 else
                   (case optionChainToSelf inner of
                      SOME rest => SOME (name :: rest)
                    | NONE => NONE)
             | _ => NONE)
          else NONE
      | _ => NONE

    fun optionPaths ty =
      case ty of
        Ir.TData (_, _, _) =>
          (case optionChainToSelf ty of
             SOME optionNames => [OptionPath ([], optionNames)]
           | NONE => [])
      | Ir.TTuple types => indexedPaths optionPaths types
      | Ir.TRecord (fields, _) =>
          indexedPaths optionPaths (List.map #2 fields)
      | _ => []
    val payloadConstructors =
      let
        fun loop (tagIndex, payloadField, constructors, acc) =
          case constructors of
            [] => List.rev acc
          | (_, argument) :: rest =>
              (case argument of
                 NONE => loop (tagIndex + 1, payloadField, rest, acc)
               | SOME ty =>
                   loop
                     ( tagIndex + 1
                     , payloadField + 1
                     , rest
                     , (tagIndex, payloadField, ty,
                        List.foldl (fn (path, _) => SOME path) NONE
                          (selfPaths ty @ optionPaths ty)) :: acc
                     ))
      in
        loop (0, 2, #constructors definition, [])
      end
    val loops =
      List.exists (fn (_, _, _, kept) => Option.isSome kept)
        payloadConstructors
    val _ = defineHeader ()
    val _ = B.label (cx, "entry")
    val nextSlot =
      if loops then B.alloca (cx, "drop.nextslot", "ptr")
      else fresh "drop.nextslot"
    val _ = B.br (cx, loopLabel)
    val _ = B.label (cx, loopLabel)

    val _ =
      B.raw (cx, node ^ " = phi ptr [ " ^ first ^ ", %entry ]" ^
                 (if loops then
                    ", [ " ^ next ^ ", %" ^ nextLabel ^ " ]"
                  else ""))
    val nullCheck =
      B.icmp (cx, "drop.null", "eq", "ptr", node, "null")
    val _ = B.condBr (cx, nullCheck, doneLabel, bodyLabel)
    val _ = B.label (cx, bodyLabel)

    val _ =
      if loops then
        (

          B.raw (cx, stackSave ^ " = call ptr @llvm.stacksave()")
        ; B.store (cx, "ptr", "null", nextSlot) )
      else ()
    val freeBlock = freshLabel "drop.freeblock"
    val tagPtr =
      B.getelementptrInbounds (cx, "drop.tagp", "%" ^ dataName, node,
                               [("i32", "0"), ("i32", "0")])
    val tag = B.load (cx, "drop.tag", "i32", tagPtr)
    val stackPtr =
      B.getelementptrInbounds (cx, "drop.stackp", "%" ^ dataName, node,
                               [("i32", "0"), ("i32", "1")])
    val stackFlag = B.load (cx, "drop.stack", "i1", stackPtr)
    val _ =
      if List.null payloadConstructors then
        B.br (cx, freeLabel)
      else
        let
          val cases =
            List.map
              (fn (tagIndex, _, _, _) =>
                ("i32 " ^ Int.toString tagIndex,
                 "drop.case" ^ Int.toString tagIndex))
              payloadConstructors
          val _ = B.switch (cx, "i32", tag, freeLabel, cases)
          val _ =
            List.app
              (fn (tagIndex, payloadField, payloadTy, kept) =>
                let
                  val _ = B.label (cx, "drop.case" ^ Int.toString tagIndex)
                  val payloadPtr =
                    B.getelementptrInbounds
                      (cx, "drop.payloadp", "%" ^ dataName, node,
                       [("i32", "0"), ("i32", Int.toString payloadField)])
                  val payloadValue =
                    B.load (cx, "drop.payload", storageTy payloadTy,
                            payloadPtr)
                  val payload =
                    { text = payloadValue, ty = payloadTy, const = false }
                  val _ =
                    case kept of
                      NONE => dropField (payload, payloadTy)
                    | SOME (DirectPath []) =>

                        B.store (cx, "ptr", payloadValue, nextSlot)
                    | SOME (DirectPath path) =>
                        let

                          val _ = dropFieldSkipping (payload, payloadTy, [path])
                          val kept =
                            B.extractvaluePath (cx, "drop.kept",
                                                llvmTy payloadTy, payloadValue,
                                                path)
                        in
                          B.store (cx, "ptr", kept, nextSlot)
                        end
                    | SOME (OptionPath (path, optionNames)) =>
                        let
                          val optionValue =
                            if List.null path then payloadValue
                            else
                              B.extractvaluePath (cx, "drop.option",
                                                  llvmTy payloadTy, payloadValue,
                                                  path)
                          val doneLabel = freshLabel "drop.opt.done"
                          fun emitLayers names value =
                            case names of
                              [] =>
                                ( B.store (cx, "ptr", value, nextSlot)
                                ; B.br (cx, doneLabel) )
                            | optionName :: rest =>
                                if InlineData.isInline optionName then

                                  let
                                    val optionTy = inlineStructTy optionName
                                    val someLabel = freshLabel "drop.opt.some"
                                    val nullLabel = freshLabel "drop.opt.none"
                                    val tag =
                                      B.extractvalue (cx, "drop.opt.tag",
                                                      optionTy, value, 0)
                                    val isSome =
                                      B.icmp (cx, "drop.opt.issome", "eq",
                                              "i32", tag, "1")
                                    val _ =
                                      B.condBr (cx, isSome, someLabel,
                                                nullLabel)
                                    val _ = B.label (cx, someLabel)
                                    val nextPayload =
                                      B.extractvalue (cx, "drop.opt.payload",
                                                      optionTy, value, 2)
                                    val _ = emitLayers rest nextPayload
                                    val _ = B.label (cx, nullLabel)
                                    val _ =
                                      B.store (cx, "ptr", "null", nextSlot)
                                  in
                                    B.br (cx, doneLabel)
                                  end
                                else
                                let
                                  val nullLabel = freshLabel "drop.opt.none"
                                  val bodyLabel = freshLabel "drop.opt.body"
                                  val someLabel = freshLabel "drop.opt.some"
                                  val freeLabel = freshLabel "drop.opt.free"
                                  val keepLabel = freshLabel "drop.opt.keep"
                                  val isNull =
                                    B.icmp (cx, "drop.opt.isnull", "eq",
                                            "ptr", value, "null")
                                  val _ =
                                    B.condBr (cx, isNull, nullLabel, bodyLabel)
                                  val _ = B.label (cx, bodyLabel)
                                  val tagPtr =
                                    B.getelementptrInbounds
                                      (cx, "drop.opt.tagp",
                                       "%" ^ optionName, value,
                                       [("i32", "0"), ("i32", "0")])
                                  val tag =
                                    B.load (cx, "drop.opt.tag", "i32", tagPtr)
                                  val isSome =
                                    B.icmp (cx, "drop.opt.issome", "eq",
                                            "i32", tag, "1")
                                  val _ =
                                    B.condBr (cx, isSome, someLabel,
                                              nullLabel)
                                  val _ = B.label (cx, someLabel)
                                  val payloadPtr =
                                    B.getelementptrInbounds
                                      (cx, "drop.opt.payloadp",
                                       "%" ^ optionName, value,
                                       [("i32", "0"), ("i32", "2")])
                                  val nextPayload =
                                    B.load (cx, "drop.opt.payload", "ptr",
                                            payloadPtr)
                                  val stackPtr =
                                    B.getelementptrInbounds
                                      (cx, "drop.opt.stackp",
                                       "%" ^ optionName, value,
                                       [("i32", "0"), ("i32", "1")])
                                  val stack =
                                    B.load (cx, "drop.opt.stack", "i1",
                                            stackPtr)
                                  val _ =
                                    B.condBr (cx, stack, keepLabel, freeLabel)
                                  val _ = B.label (cx, freeLabel)
                                  val _ = freeNode (value, optionName)
                                  val _ = B.br (cx, keepLabel)
                                  val _ = B.label (cx, keepLabel)
                                  val _ = emitLayers rest nextPayload
                                  val _ = B.label (cx, nullLabel)
                                  val _ =
                                    B.store (cx, "ptr", "null", nextSlot)
                                in
                                  B.br (cx, doneLabel)
                                end
                        in

                          ( dropValueSkipping (payload, payloadTy, [path])
                          ; emitLayers optionNames optionValue
                          ; B.label (cx, doneLabel) )
                        end
                in
                  B.br (cx, freeLabel)
                end)
              payloadConstructors
        in
          ()
        end
    val _ = B.label (cx, freeLabel)
    val afterFree = if loops then nextLabel else doneLabel
    val _ = B.condBr (cx, stackFlag, afterFree, freeBlock)
    val _ = B.label (cx, freeBlock)
    val _ = freeNode (node, dataName)
    val _ = B.br (cx, afterFree)
    val _ =
      if loops then
        ( B.label (cx, nextLabel)
        ;
          B.raw (cx, next ^ " = load ptr, ptr " ^ nextSlot)
        ; B.callVoid (cx, "llvm.stackrestore", "ptr " ^ stackSave)
        ; B.br (cx, loopLabel) )
      else ()
    val _ = B.label (cx, doneLabel)
    val _ = B.retVoid cx

    val _ = B.raw (cx, "}")
  in
    LlvmEmit.flushEntryAllocas cx
  end
  end

fun generateCopyFunction (cx : LlvmCtx.t) (definition : Ir.dataDef) =
  let
    val freshLabel = LlvmEmit.freshLabel cx
    val copyValue = LlvmValue.copyValue cx
    val copyValueSkipping = LlvmValue.copyValueSkipping cx

    val _ = (#entryAllocas cx) := []
      in
  if InlineData.isInline (#name definition) then
    generateInlineTransform cx ("copy", NONE, copyValue) definition
  else
  let
    val dataName = #name definition
    val first = "%first"

    val payloadConstructors =
      let
        fun selfPaths ty =
          case ty of
            Ir.TData (name, _, _) =>
              if name = dataName then [[]] else []
          | Ir.TTuple types => indexedPaths selfPaths types
          | Ir.TRecord (fields, _) =>
              indexedPaths selfPaths (List.map #2 fields)
          | _ => []
        and indexedPaths pathsOf types =
          List.concat
            (List.tabulate
               (List.length types,
                fn index =>
                  List.map (fn path => index :: path)
                    (pathsOf (List.nth (types, index)))))
        fun loop (tagIndex, payloadField, constructors, acc) =
          case constructors of
            [] => List.rev acc
          | (_, argument) :: rest =>
              (case argument of
                 NONE => loop (tagIndex + 1, payloadField, rest, acc)
               | SOME ty =>
                   let
                     val kept =
                       case selfPaths ty of
                         path :: _ => SOME path
                       | [] => NONE
                   in
                     loop
                       ( tagIndex + 1
                       , payloadField + 1
                       , rest
                       , (tagIndex, payloadField, ty, kept) :: acc
                       )
                   end)
      in
        loop (0, 2, #constructors definition, [])
      end
    val loops =
      List.exists
        (fn (_, _, _, kept) =>
           case kept of SOME _ => true | NONE => false)
        payloadConstructors
    val nodeSlot = B.allocaEntry (cx, "copy.nodeslot", "ptr")
    val headSlot = B.allocaEntry (cx, "copy.headslot", "ptr")
    val prevSlot = B.allocaEntry (cx, "copy.prevslot", "ptr")
    val loopLabel = freshLabel "copy.loop"
    val bodyLabel = freshLabel "copy.body"
    val doneLabel = freshLabel "copy.done"

    val _ = B.raw (cx, "define ptr @yack_copy_" ^ dataName ^ "(ptr " ^
                       first ^ ") {")
    val _ = B.label (cx, "entry")
    val _ = B.store (cx, "ptr", first, nodeSlot)
    val _ = B.store (cx, "ptr", "null", headSlot)
    val _ = B.store (cx, "ptr", "null", prevSlot)
    val _ = B.br (cx, loopLabel)
    val _ = B.label (cx, loopLabel)
    val node = B.load (cx, "copy.node", "ptr", nodeSlot)
    val isNull = B.icmp (cx, "copy.isnull", "eq", "ptr", node, "null")
    val _ = B.condBr (cx, isNull, doneLabel, bodyLabel)
    val _ = B.label (cx, bodyLabel)
    val memory =
      if #stackMode cx then
        let
          val sizePtr =
            B.getelementptr (cx, "copy.sizeptr", "%" ^ dataName, "null",
                             [("i32", "1")])
          val size = B.ptrtoint (cx, "copy.size", "ptr", sizePtr, "i64")
        in
          B.call (cx, "copy.mem", "ptr", "yack_alloc", "i64 " ^ size)
        end
      else
        B.allocCell (cx, "copy.mem", dataName)

    val _ =
      if loops then
        let
          val firstCopyLabel = freshLabel "copy.first"
          val linkLabel = freshLabel "copy.link"
          val afterLink = freshLabel "copy.afterlink"
          val previous = B.load (cx, "copy.prev", "ptr", prevSlot)
          val noPrevious =
            B.icmp (cx, "copy.noprev", "eq", "ptr", previous, "null")
          val _ = B.condBr (cx, noPrevious, firstCopyLabel, linkLabel)
          val _ = B.label (cx, firstCopyLabel)
          val _ = B.store (cx, "ptr", memory, headSlot)
          val _ = B.br (cx, afterLink)
          val _ = B.label (cx, linkLabel)
          val _ = B.store (cx, "ptr", memory, previous)
          val _ = B.br (cx, afterLink)
          val _ = B.label (cx, afterLink)
        in
          ()
        end
      else
        B.store (cx, "ptr", memory, headSlot)
    val sourceTagPtr =
      B.getelementptrInbounds (cx, "copy.tagp", "%" ^ dataName, node,
                               [("i32", "0"), ("i32", "0")])
    val sourceTag = B.load (cx, "copy.tag", "i32", sourceTagPtr)
    val destTagPtr =
      B.getelementptrInbounds (cx, "copy.desttagp", "%" ^ dataName, memory,
                               [("i32", "0"), ("i32", "0")])
    val _ = B.store (cx, "i32", sourceTag, destTagPtr)
    val destFlagPtr =
      B.getelementptrInbounds (cx, "copy.destflagp", "%" ^ dataName, memory,
                               [("i32", "0"), ("i32", "1")])
    val _ = B.store (cx, "i1", "false", destFlagPtr)
    val _ =
      if List.null payloadConstructors then
        B.br (cx, doneLabel)
      else
        let
          val cases =
            List.map
              (fn (tagIndex, _, _, _) =>
                ("i32 " ^ Int.toString tagIndex,
                 "copy.case" ^ Int.toString tagIndex))
              payloadConstructors
          val _ = B.switch (cx, "i32", sourceTag, doneLabel, cases)
          val _ =
            List.app
              (fn (tagIndex, payloadField, payloadTy, kept) =>
                let
                  val _ = B.label (cx, "copy.case" ^ Int.toString tagIndex)
                  val sourcePtr =
                    B.getelementptrInbounds
                      (cx, "copy.payloadsrc", "%" ^ dataName, node,
                       [("i32", "0"), ("i32", Int.toString payloadField)])
                  val sourceValue =
                    B.load (cx, "copy.payload", storageTy payloadTy,
                            sourcePtr)
                  val payload =
                    { text = sourceValue, ty = payloadTy, const = false }
                  val copiedValue =
                    case kept of
                      NONE => copyValue (payload, payloadTy)
                    | SOME path =>
                        if List.null path then
                          { text = "zeroinitializer"
                          , ty = payloadTy
                          , const = false
                          }
                        else
                          copyValueSkipping
                            (payload, payloadTy, [path])
                  val destPtr =
                    B.getelementptrInbounds
                      (cx, "copy.payloaddst", "%" ^ dataName, memory,
                       [("i32", "0"), ("i32", Int.toString payloadField)])
                  val (copiedTy, copiedText) = storeOperand copiedValue
                  val _ = B.store (cx, copiedTy, copiedText, destPtr)
                in
                  case kept of
                    NONE => B.br (cx, doneLabel)
                  | SOME path =>
                      let
                        val destKeptPtr =
                          B.getelementptrInbounds
                            (cx, "copy.keptptr", "%" ^ dataName, memory,
                             [("i32", "0"), ("i32", Int.toString payloadField)] @
                             List.map (fn index => ("i32", Int.toString index))
                               path)
                        val _ = B.store (cx, "ptr", destKeptPtr, prevSlot)
                        val nextValue =
                          if List.null path then sourceValue
                          else
                            B.extractvaluePath
                              (cx, "copy.kept", llvmTy payloadTy, sourceValue,
                               path)
                        val _ = B.store (cx, "ptr", nextValue, nodeSlot)
                      in
                        B.br (cx, loopLabel)
                      end
                end)
              payloadConstructors
        in
          ()
        end
    val _ = B.label (cx, doneLabel)

    val head = B.load (cx, "copy.head", "ptr", headSlot)
    val _ = B.ret (cx, "ptr", head)

    val _ = B.raw (cx, "}")
  in
    LlvmEmit.flushEntryAllocas cx
  end
  end

fun generateNormaliseFunction (cx : LlvmCtx.t) (mode, definition : Ir.dataDef) =
  let
    val fresh = LlvmEmit.fresh cx
    val freshLabel = LlvmEmit.freshLabel cx
    val storeValueIn = LlvmRoot.storeValueIn cx
    val rootValue = LlvmRoot.rootValue cx
    val stackMode = #stackMode cx

    val _ = (#entryAllocas cx) := []
  in
  if InlineData.isInline (#name definition) then
    if mode = "store" then
      generateInlineTransform
        cx
        ("store", SOME "ptr %region",
         fn (value, ty) => storeValueIn ("%region", value, ty))
        definition
    else
      generateInlineTransform cx ("root", NONE, rootValue) definition
  else
  let
    val dataName = #name definition
    val storeMode = (mode = "store")
    val node = "%node"
    val keepLabel = freshLabel "root.keep"
    val forceLabel = freshLabel "root.force"
    val checkLabel = freshLabel "root.check"
    val sourceTag = fresh "root.tag"

    fun orReg (left, right) =
      if left = "false" then right
      else if right = "false" then left
      else B.orb (cx, "root.changed.or", "i1", left, right)

    fun changedValue (original : value, rooted : value, ty) =
      case ty of
        Ir.TString =>
          let
            val oldData = Str.data (cx, #text original)
            val newData = Str.data (cx, #text rooted)
          in
            B.icmp (cx, "root.strchanged", "ne", "ptr", oldData, newData)
          end
      | Ir.TData (name, _, _) =>
          if InlineData.isInline name then

            let
              fun loop (index, remaining, acc) =
                case remaining of
                  [] => acc
                | fieldTy :: rest =>
                    let
                      val oldField =
                        B.extractvalue (cx, "root.oldfield", llvmTy ty,
                                        #text original, index)
                      val newField =
                        B.extractvalue (cx, "root.newfield", llvmTy ty,
                                        #text rooted, index)
                      val fieldChanged =
                        changedValue
                          ( { text = oldField, ty = fieldTy, const = false }
                          , { text = newField, ty = fieldTy, const = false }
                          , fieldTy
                          )
                    in
                      loop (index + 1, rest, orReg (acc, fieldChanged))
                    end
            in
              loop (2, InlineData.payloadTypes name, "false")
            end
          else
            B.icmp (cx, "root.datachanged", "ne", "ptr", #text original,
                    #text rooted)
      | Ir.TTuple types =>
          let
            fun loop (index, remaining, acc) =
              case remaining of
                [] => acc
              | fieldTy :: rest =>
                  let
                    val oldField =
                      B.extractvalue (cx, "root.oldfield", llvmTy ty,
                                      #text original, index)
                    val newField =
                      B.extractvalue (cx, "root.newfield", llvmTy ty,
                                      #text rooted, index)
                    val fieldChanged =
                      changedValue
                        ( { text = oldField, ty = fieldTy, const = false }
                        , { text = newField, ty = fieldTy, const = false }
                        , fieldTy
                        )
                  in
                    loop (index + 1, rest, orReg (acc, fieldChanged))
                  end
          in
            loop (0, types, "false")
          end
      | Ir.TRecord (fields, _) =>
          let
            fun loop (index, remaining, acc) =
              case remaining of
                [] => acc
              | (_, fieldTy) :: rest =>
                  let
                    val oldField =
                      B.extractvalue (cx, "root.oldfield", llvmTy ty,
                                      #text original, index)
                    val newField =
                      B.extractvalue (cx, "root.newfield", llvmTy ty,
                                      #text rooted, index)
                    val fieldChanged =
                      changedValue
                        ( { text = oldField, ty = fieldTy, const = false }
                        , { text = newField, ty = fieldTy, const = false }
                        , fieldTy
                        )
                  in
                    loop (index + 1, rest, orReg (acc, fieldChanged))
                  end
          in
            loop (0, fields, "false")
          end
      | _ => "false"

    val payloadConstructors =
      let
        fun loop (tagIndex, payloadField, constructors, acc) =
          case constructors of
            [] => List.rev acc
          | (_, argument) :: rest =>
              (case argument of
                 NONE => loop (tagIndex + 1, payloadField, rest, acc)
               | SOME ty =>
                   loop
                     ( tagIndex + 1
                     , payloadField + 1
                     , rest
                     , (tagIndex, payloadField, ty) :: acc
                     ))
      in
        loop (0, 2, #constructors definition, [])
      end

    val nullaryTags =
      let
        fun loop (tagIndex, constructors, acc) =
          case constructors of
            [] => List.rev acc
          | (_, NONE) :: rest => loop (tagIndex + 1, rest, tagIndex :: acc)
          | (_, SOME _) :: rest => loop (tagIndex + 1, rest, acc)
      in
        loop (0, #constructors definition, [])
      end

    fun payloadAddress (payloadField) =
      B.getelementptrInbounds (cx, "root.payloadsrc", "%" ^ dataName, node,
                               [("i32", "0"),
                                ("i32", Int.toString payloadField)])

    fun loadPayload (payloadField, payloadTy) =
      let
        val pointer = payloadAddress payloadField
        val value = B.load (cx, "root.payload", storageTy payloadTy, pointer)
      in
        { text = value, ty = payloadTy, const = false }
      end

    fun emitCopyHeader (memory) =
      let
        val destTagPtr =
          B.getelementptrInbounds (cx, "root.desttagp", "%" ^ dataName,
                                   memory, [("i32", "0"), ("i32", "0")])
        val _ = B.store (cx, "i32", sourceTag, destTagPtr)
        val destFlagPtr =
          B.getelementptrInbounds (cx, "root.destflagp", "%" ^ dataName,
                                   memory, [("i32", "0"), ("i32", "1")])
      in
        B.store (cx, "i1", "false", destFlagPtr)
      end

    fun emitAllocate () =
      let

        val memory =
          if stackMode orelse storeMode then
            let
              val sizePtr =
                B.getelementptr (cx, "root.sizeptr", "%" ^ dataName, "null",
                                 [("i32", "1")])
              val size = B.ptrtoint (cx, "root.size", "ptr", sizePtr, "i64")
            in
              if storeMode then
                B.call (cx, "root.mem", "ptr", "yack_owner_alloc",
                        "ptr %region, i64 " ^ size)
              else
                B.call (cx, "root.mem", "ptr", "yack_root_alloc",
                        "i64 " ^ size)
            end
          else
            B.allocCell (cx, "root.mem", dataName)
        val _ = emitCopyHeader memory
      in
        memory
      end

    fun emitFreeOldNode () =
      let
        val freeLabel = freshLabel "root.freeold"
        val doneLabel = freshLabel "root.freedone"
        val stackPtr =
          B.getelementptrInbounds (cx, "root.stackp", "%" ^ dataName, node,
                                   [("i32", "0"), ("i32", "1")])
        val stackFlag = B.load (cx, "root.stack", "i1", stackPtr)
        val _ = B.condBr (cx, stackFlag, doneLabel, freeLabel)
        val _ = B.label (cx, freeLabel)

        val _ =
          if stackMode orelse storeMode then
            B.callVoid (cx, "yack_free", "ptr " ^ node)
          else
            B.freeCell (cx, dataName, node)
      in
        ( B.br (cx, doneLabel)
        ; B.label (cx, doneLabel) )
      end

    fun emitCopyPayload (payloadField, payloadTy, rooted) =
      let
        val memory = emitAllocate ()
        val destPtr =
          B.getelementptrInbounds (cx, "root.payloaddst", "%" ^ dataName,
                                   memory,
                                   [("i32", "0"),
                                    ("i32", Int.toString payloadField)])
        val _ = B.store (cx, storageTy payloadTy, #text rooted, destPtr)
        val _ = emitFreeOldNode ()
      in
        B.ret (cx, "ptr", memory)
      end

    fun emitEmptyCopy () =
      let
        val memory = emitAllocate ()
        val _ = emitFreeOldNode ()
      in
        B.ret (cx, "ptr", memory)
      end
    val nullLabel = freshLabel "root.null"
    val bodyLabel = freshLabel "root.body"
  in
    let

      val _ =
        B.raw (cx, "define ptr @yack_" ^ mode ^ "_" ^ dataName ^ "(ptr " ^
                   (if storeMode then "%region, ptr " else "") ^ node ^ ") {")
      val _ = B.label (cx, "entry")
      val isNull = B.icmp (cx, "root.isnull", "eq", "ptr", node, "null")
      val _ = B.condBr (cx, isNull, nullLabel, bodyLabel)
      val _ = B.label (cx, nullLabel)
      val _ = B.ret (cx, "ptr", "null")
      val _ = B.label (cx, bodyLabel)
      val sourceTagPtr =
        B.getelementptrInbounds (cx, "root.tagp", "%" ^ dataName, node,
                                 [("i32", "0"), ("i32", "0")])

      val _ = B.raw (cx, sourceTag ^ " = load i32, ptr " ^ sourceTagPtr)

      val _ =
        if stackMode then
          let
            val notRootLabel = freshLabel "root.notroot"
            val inRoot =
              if storeMode then
                B.call (cx, "root.inroot", "i1", "yack_region_owns",
                        "ptr %region, ptr " ^ node)
              else
                B.call (cx, "root.inroot", "i1", "yack_root_owns",
                        "ptr " ^ node)
            val _ = B.condBr (cx, inRoot, checkLabel, notRootLabel)
            val _ = B.label (cx, notRootLabel)
          in
            case nullaryTags of
              [] => B.br (cx, forceLabel)
            | _ =>
                let
                  val tests =
                    List.map
                      (fn tagIndex =>
                         B.icmp (cx, "root.unit", "eq", "ptr", node,
                                 "@yack_unit_" ^ dataName ^ "_" ^
                                 Int.toString tagIndex))
                      nullaryTags
                  val anyUnit =
                    List.foldl (fn (test, acc) => orReg (acc, test))
                      "false" tests
                in
                  B.condBr (cx, anyUnit, keepLabel, forceLabel)
                end
          end
        else
          let
            val inArena =
              B.call (cx, "root.inarena", "i1", "yack_ptr_in_arena",
                      "ptr " ^ node)
          in
            B.condBr (cx, inArena, forceLabel, checkLabel)
          end
      val _ = B.label (cx, keepLabel)
      val _ = B.ret (cx, "ptr", node)
    in
      ( if List.null payloadConstructors then
          ( B.label (cx, forceLabel)
          ; emitEmptyCopy ()
          ; B.label (cx, checkLabel)
          ; B.ret (cx, "ptr", node) )
        else
          let
            fun cases prefix =
              List.map
                (fn (tagIndex, _, _) =>
                   ("i32 " ^ Int.toString tagIndex,
                    "root.case." ^ prefix ^ Int.toString tagIndex))
                payloadConstructors
            fun emitCases (prefix, force) =
              List.app
                (fn (tagIndex, payloadField, payloadTy) =>
                   let
                     val caseLabel =
                       "root.case." ^ prefix ^ Int.toString tagIndex
                     val copyLabel =
                       "root.copy." ^ prefix ^ Int.toString tagIndex
                     val _ = B.label (cx, caseLabel)
                     val sourceValue = loadPayload (payloadField, payloadTy)
                     val rooted =
                       if storeMode then
                         storeValueIn ("%region", sourceValue, payloadTy)
                       else rootValue (sourceValue, payloadTy)
                     val _ =
                       if force then
                         B.br (cx, copyLabel)
                       else
                         let
                           val changed =
                             changedValue (sourceValue, rooted, payloadTy)
                         in
                           B.condBr (cx, changed, copyLabel, keepLabel)
                         end
                     val _ = B.label (cx, copyLabel)
                   in
                     emitCopyPayload (payloadField, payloadTy, rooted)
                   end)
                payloadConstructors
          in
            ( B.label (cx, forceLabel)
            ; B.switch (cx, "i32", sourceTag, "root.copy.empty.force",
                        cases "force")
            ; emitCases ("force", true)
            ; B.label (cx, "root.copy.empty.force")
            ; emitEmptyCopy ()
            ; B.label (cx, checkLabel)
            ; B.switch (cx, "i32", sourceTag, keepLabel, cases "check")
            ; emitCases ("check", false) )
          end
      ;
        B.raw (cx, "}")
      ;

        LlvmEmit.flushEntryAllocas cx )
    end
  end
  end

    fun generateDropFunction (cx : LlvmCtx.t) definition =
      generateDropFunctionWith cx false definition
    fun generateOwnerDropFunction (cx : LlvmCtx.t) definition =
      generateDropFunctionWith cx true definition
    fun generateRootFunction (cx : LlvmCtx.t) definition =
      generateNormaliseFunction cx ("root", definition)
    fun generateStoreFunction (cx : LlvmCtx.t) definition =
      generateNormaliseFunction cx ("store", definition)
end
