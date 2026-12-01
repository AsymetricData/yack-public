structure LlvmBuiltinBytes =
struct
  open LlvmTypes
  structure B = LlvmBuild

  fun lower (cx : LlvmCtx.t) (locals, name, arguments, resultTy, site) =
    let
      val freshLabel = LlvmEmit.freshLabel cx
      val lowerExpr = LlvmCtx.lowerExpr cx
      val allocStack = LlvmLocal.allocStack cx
      val allocString = LlvmLocal.allocStringForSite cx site
      val coerce = LlvmValue.coerce cx
      val dropValue = LlvmDrop.dropValue cx
      val needsDrop = LlvmDrop.needsDrop
      val currentRegionArg = #currentRegionArg cx
      val currentDestArg = #currentDestArg cx
      val stackMode = #stackMode cx
      val lowerCtor = LlvmCtor.lowerCtor cx
      val lowered =
        List.map
          (fn (argument, consume) =>
             (lowerExpr locals argument, consume))
          arguments
      val headerTy = "{ ptr, i64, i64, ptr }"
      val unitValue = { text = "", ty = Ir.Unit, const = true }

      fun fieldPointer header index =
        B.getelementptr (cx, "bytes.fieldp", headerTy, header,
                         [ ("i32", "0"), ("i32", Int.toString index) ])

      fun loadField value index storage =
        let
          val pointer = fieldPointer (#text value) index
        in
          B.load (cx, "bytes.field", storage, pointer)
        end

      fun storeField header index storage text =
        let val pointer = fieldPointer header index in
          B.store (cx, storage, text, pointer)
        end

      fun allocRegion () =
        case Ir.baseSite site of
          Ir.Current => !currentRegionArg
        | Ir.Destination => !currentDestArg
        | Ir.Root => "@yack_root_region"
        | Ir.NativeStack => !currentDestArg

      fun allocArray (size : string) =
        if stackMode then
          (case Ir.baseSite site of
             Ir.Current =>
               ( LlvmLocal.ensureRegionFor cx (!currentRegionArg)
               ; B.call (cx, "bytes.alloc", "ptr", "yack_region_alloc",
                         "ptr " ^ allocRegion () ^ ", i64 " ^ size)
               )
           | Ir.Root =>
               B.call (cx, "bytes.alloc", "ptr", "yack_root_alloc",
                       "i64 " ^ size)
           | _ =>
               B.call (cx, "bytes.alloc", "ptr", "yack_region_alloc_direct",
                       "ptr " ^ allocRegion () ^ ", i64 " ^ size))
        else
          B.call (cx, "bytes.alloc", "ptr", "yack_root_alloc", "i64 " ^ size)

      fun makeArray (data, length) =
        let
          val header = allocArray "32"
          val () = storeField header 0 "ptr" data
          val () = storeField header 1 "i64" length
          val () = storeField header 2 "i64" length
          val owner = if stackMode then allocRegion () else "null"
          val () = storeField header 3 "ptr" owner
        in
          { text = header, ty = resultTy, const = false }
        end

      fun makeString (memory, length) =
        let
          val v2 = Str.make (cx, memory, length, "true")
        in
          { text = v2, ty = Ir.TString, const = false }
        end

      fun dropString value =
        Str.drop (cx, #text value)

      fun ioErrorValue text =
        lowerExpr locals (Ir.StringLit (text, Ir.TString))
      fun ioResult constructor argument =
        case resultTy of
          Ir.TData (dataName, _, _) =>
            lowerCtor
              (dataName, constructor, SOME argument, resultTy,
               ref (Ir.Base Ir.Destination))
        | _ => argument

      fun transferData (callee, flags, errorText, fd, data, length, offset, count) =
        let
          val slot = allocStack resultTy
          val validLabel = freshLabel "bytes.transfer.valid"
          val invalidLabel = freshLabel "bytes.transfer.invalid"
          val errorLabel = freshLabel "bytes.transfer.error"
          val againLabel = freshLabel "bytes.transfer.again"
          val successLabel = freshLabel "bytes.transfer.success"
          val doneLabel = freshLabel "bytes.transfer.done"
          val offset64 =
            B.sext (cx, "bytes.offset64", "i32", #text offset, "i64")
          val count64 =
            B.sext (cx, "bytes.count64", "i32", #text count, "i64")
          val offsetOk =
            B.icmp (cx, "bytes.offset.ok", "sge", "i64", offset64, "0")
          val countOk =
            B.icmp (cx, "bytes.count.ok", "sge", "i64", count64, "0")
          val endOffset =
            B.add (cx, "bytes.end", "i64", offset64, count64)
          val endOk =
            B.icmp (cx, "bytes.end.ok", "sle", "i64", endOffset, length)
          val valid1 =
            B.andb (cx, "bytes.valid1", "i1", offsetOk, countOk)
          val valid =
            B.andb (cx, "bytes.valid", "i1", valid1, endOk)
          val () = B.condBr (cx, valid, validLabel, invalidLabel)
          val () = B.label (cx, invalidLabel)
          val invalidValue =
            ioResult "Error" (ioErrorValue "buffer out of bounds")
          val () = B.store (cx, llvmTy resultTy, #text invalidValue, slot)
          val () = B.br (cx, doneLabel)
          val () = B.label (cx, validLabel)
          val destination =
            B.getelementptr (cx, "bytes.destination", "i8", data,
                             [ ("i64", offset64) ])
          val transferred =
            B.call (cx, "bytes.transferred", "i64", callee,
                    "i32 " ^ #text fd ^ ", ptr " ^ destination ^
                    ", i64 " ^ count64 ^ ", i32 " ^ flags)
          val negative =
            B.icmp (cx, "bytes.negative", "slt", "i64", transferred, "0")
          val () = B.condBr (cx, negative, errorLabel, successLabel)
          val () = B.label (cx, errorLabel)
          val errnoPtr =
            B.call (cx, "bytes.errnop", "ptr", "__errno_location", "")
          val errnoValue = B.load (cx, "bytes.errno", "i32", errnoPtr)
          val wouldBlock =
            B.icmp (cx, "bytes.wouldblock", "eq", "i32", errnoValue, "11")
          val () =
            B.condBr (cx, wouldBlock, againLabel, errorLabel ^ ".real")
          val () = B.label (cx, errorLabel ^ ".real")
          val errorValue = ioResult "Error" (ioErrorValue errorText)
          val () = B.store (cx, llvmTy resultTy, #text errorValue, slot)
          val () = B.br (cx, doneLabel)
          val () = B.label (cx, againLabel)
          val againValue =
            ioResult "Ok" { text = "-1", ty = Ir.Int 32, const = true }
          val () = B.store (cx, llvmTy resultTy, #text againValue, slot)
          val () = B.br (cx, doneLabel)
          val () = B.label (cx, successLabel)
          val transferred32 =
            B.trunc (cx, "bytes.transferred32", "i64", transferred, "i32")
          val successValue =
            ioResult "Ok"
              { text = transferred32, ty = Ir.Int 32, const = false }
          val () = B.store (cx, llvmTy resultTy, #text successValue, slot)
          val () = B.br (cx, doneLabel)
          val () = B.label (cx, doneLabel)
          val result = B.load (cx, "bytes.result", llvmTy resultTy, slot)
        in
          { text = result, ty = resultTy, const = false }
        end

      fun transfer (callee, flags, errorText, fd, buffer, offset, count) =
        let
          val data = loadField buffer 0 "ptr"
          val length = loadField buffer 1 "i64"
        in
          transferData
            (callee, flags, errorText, fd, data, length, offset, count)
        end
    in
      case (name, lowered) of
        ("bytes_from_string", [(value, consume)]) =>
          let
            val data = Str.data (cx, #text value)
            val length = Str.length (cx, #text value)
            val memory = allocArray length

            val () =
              B.callDiscard (cx, "ptr", "memcpy",
                             "ptr " ^ memory ^ ", ptr " ^
                             data ^ ", i64 " ^ length)
            val array = makeArray (memory, length)
            val () = if consume then dropString value else ()
          in
            array
          end
      | ("bytes_to_string", [(value, _)]) =>
          let
            val data = loadField value 0 "ptr"
            val length = loadField value 1 "i64"
            val size = B.add (cx, "bytes.string.size", "i64", length, "1")
            val memory = allocString size

            val () =
              B.callDiscard (cx, "ptr", "memcpy",
                             "ptr " ^ memory ^ ", ptr " ^
                             data ^ ", i64 " ^ length)
            val endPtr =
              B.getelementptr (cx, "bytes.string.end", "i8", memory,
                               [ ("i64", length) ])
            val () = B.store (cx, "i8", "0", endPtr)
            val v2 = Str.make (cx, memory, length, "true")
          in
            { text = v2, ty = resultTy, const = false }
          end
      | ("bytes_to_string_range",
         [(value, _), (offset, _), (count, _)]) =>
          let
            val slot = allocStack resultTy
            val data = loadField value 0 "ptr"
            val length = loadField value 1 "i64"
            val validLabel = freshLabel "bytes.range.valid"
            val invalidLabel = freshLabel "bytes.range.invalid"
            val doneLabel = freshLabel "bytes.range.done"
            val offset64 =
              B.sext (cx, "bytes.range.offset64", "i32", #text offset, "i64")
            val count64 =
              B.sext (cx, "bytes.range.count64", "i32", #text count, "i64")
            val offsetOk =
              B.icmp (cx, "bytes.range.offset.ok", "sge", "i64", offset64, "0")
            val countOk =
              B.icmp (cx, "bytes.range.count.ok", "sge", "i64", count64, "0")
            val endOffset =
              B.add (cx, "bytes.range.end", "i64", offset64, count64)
            val endOk =
              B.icmp (cx, "bytes.range.end.ok", "sle", "i64", endOffset,
                      length)
            val valid1 =
              B.andb (cx, "bytes.range.valid1", "i1", offsetOk, countOk)
            val valid =
              B.andb (cx, "bytes.range.valid", "i1", valid1, endOk)
            val () = B.condBr (cx, valid, validLabel, invalidLabel)
            val () = B.label (cx, invalidLabel)
            val emptyMemory = allocString "1"
            val () = B.store (cx, "i8", "0", emptyMemory)
            val emptyString = makeString (emptyMemory, "0")
            val () = B.store (cx, llvmTy resultTy, #text emptyString, slot)
            val () = B.br (cx, doneLabel)
            val () = B.label (cx, validLabel)
            val source =
              B.getelementptr (cx, "bytes.range.source", "i8", data,
                               [ ("i64", offset64) ])
            val size = B.add (cx, "bytes.range.size", "i64", count64, "1")
            val memory = allocString size

            val () =
              B.callDiscard (cx, "ptr", "memcpy",
                             "ptr " ^ memory ^ ", ptr " ^
                             source ^ ", i64 " ^ count64)
            val endPtr =
              B.getelementptr (cx, "bytes.range.endptr", "i8", memory,
                               [ ("i64", count64) ])
            val () = B.store (cx, "i8", "0", endPtr)
            val stringValue = makeString (memory, count64)
            val () = B.store (cx, llvmTy resultTy, #text stringValue, slot)
            val () = B.br (cx, doneLabel)
            val () = B.label (cx, doneLabel)
            val result = B.load (cx, "bytes.range.result", llvmTy resultTy, slot)
          in
            { text = result, ty = resultTy, const = false }
          end
      | ("bytes_header_end", [(value, _), (start, _), (limit, _)]) =>
          let
            val data = loadField value 0 "ptr"
            val loopLabel = freshLabel "bytes.header.loop"
            val bodyLabel = freshLabel "bytes.header.body"
            val nextLabel = freshLabel "bytes.header.next"
            val matchLabel = freshLabel "bytes.header.match"
            val doneLabel = freshLabel "bytes.header.done"
            val resultSlot = B.alloca (cx, "bytes.header.result", "i32")
            val () = B.store (cx, "i32", "-1", resultSlot)
            val indexSlot = B.alloca (cx, "bytes.header.indexslot", "i64")
            val start64 =
              B.sext (cx, "bytes.header.start64", "i32", #text start, "i64")
            val limit64 =
              B.sext (cx, "bytes.header.limit64", "i32", #text limit, "i64")
            val () = B.store (cx, "i64", start64, indexSlot)
            val stop = B.sub (cx, "bytes.header.stop", "i64", limit64, "3")
            val () = B.br (cx, loopLabel)
            val () = B.label (cx, loopLabel)
            val index = B.load (cx, "bytes.header.index", "i64", indexSlot)
            val condition =
              B.icmp (cx, "bytes.header.condition", "slt", "i64", index, stop)
            val () = B.condBr (cx, condition, bodyLabel, doneLabel)
            val () = B.label (cx, bodyLabel)
            val pointer =
              B.getelementptr (cx, "bytes.header.pointer", "i8", data,
                               [ ("i64", index) ])
            val b0 = B.load (cx, "bytes.header.b0", "i8", pointer)
            val isCr = B.icmp (cx, "bytes.header.cr", "eq", "i8", b0, "13")
            val () = B.condBr (cx, isCr, nextLabel, nextLabel)
            val () = B.label (cx, nextLabel)
            val pointer1 =
              B.getelementptr (cx, "bytes.header.pointer.1", "i8", pointer,
                               [ ("i64", "1") ])
            val b1 = B.load (cx, "bytes.header.b1", "i8", pointer1)
            val isLf = B.icmp (cx, "bytes.header.lf", "eq", "i8", b1, "10")
            val all0 = B.andb (cx, "bytes.header.all0", "i1", isCr, isLf)
            val pointer2 =
              B.getelementptr (cx, "bytes.header.pointer.2", "i8", pointer,
                               [ ("i64", "2") ])
            val b2 = B.load (cx, "bytes.header.b2", "i8", pointer2)
            val isCr2 = B.icmp (cx, "bytes.header.cr2", "eq", "i8", b2, "13")
            val pointer3 =
              B.getelementptr (cx, "bytes.header.pointer.3", "i8", pointer,
                               [ ("i64", "3") ])
            val b3 = B.load (cx, "bytes.header.b3", "i8", pointer3)
            val isLf2 = B.icmp (cx, "bytes.header.lf2", "eq", "i8", b3, "10")
            val all = B.andb (cx, "bytes.header.all", "i1", all0, isCr2)
            val allFull =
              B.andb (cx, "bytes.header.all.2", "i1", all, isLf2)
            val () = B.condBr (cx, allFull, matchLabel, nextLabel ^ ".2")
            val () = B.label (cx, matchLabel)
            val matched =
              B.add (cx, "bytes.header.matched", "i64", index, "4")
            val matched32 =
              B.trunc (cx, "bytes.header.matched.32", "i64", matched, "i32")
            val () = B.store (cx, "i32", matched32, resultSlot)
            val () = B.br (cx, doneLabel)
            val () = B.label (cx, nextLabel ^ ".2")
            val next = B.add (cx, "bytes.header.next", "i64", index, "1")
            val () = B.store (cx, "i64", next, indexSlot)
            val () = B.br (cx, loopLabel)
            val () = B.label (cx, doneLabel)
            val result = B.load (cx, "bytes.header.value", "i32", resultSlot)
          in
            { text = result, ty = resultTy, const = false }
          end
      | ("bytes_write_string", [(value, _), (offset, _), (limit, _), (text, _)]) =>
          let
            val data = loadField value 0 "ptr"
            val length = loadField value 1 "i64"
            val validLabel = freshLabel "bytes.write.valid"
            val doneLabel = freshLabel "bytes.write.done"
            val textData = Str.data (cx, #text text)
            val textLength = Str.length (cx, #text text)
            val offset64 =
              B.sext (cx, "bytes.write.offset64", "i32", #text offset, "i64")
            val limit64 =
              B.sext (cx, "bytes.write.limit64", "i32", #text limit, "i64")
            val endOffset =
              B.add (cx, "bytes.write.end", "i64", offset64, textLength)
            val offsetOk =
              B.icmp (cx, "bytes.write.offset.ok", "sge", "i64", offset64, "0")
            val limitOk =
              B.icmp (cx, "bytes.write.limit.ok", "sle", "i64", offset64,
                      limit64)
            val boundsOk =
              B.andb (cx, "bytes.write.bounds.ok", "i1", offsetOk, limitOk)
            val endOk =
              B.icmp (cx, "bytes.write.end.ok", "sle", "i64", endOffset,
                      length)
            val valid1 =
              B.andb (cx, "bytes.write.valid1", "i1", boundsOk, endOk)
            val valid =
              B.icmp (cx, "bytes.write.valid", "sle", "i64", endOffset,
                      limit64)
            val validLimit =
              B.andb (cx, "bytes.write.valid1.limit", "i1", valid1, valid)
            val slot = B.alloca (cx, "bytes.write.slot", "i32")
            val () = B.store (cx, "i32", "-2", slot)
            val () = B.condBr (cx, validLimit, validLabel, doneLabel)
            val () = B.label (cx, validLabel)
            val destination =
              B.getelementptr (cx, "bytes.write.destination", "i8", data,
                               [ ("i64", offset64) ])

            val () =
              B.callDiscard (cx, "ptr", "memcpy",
                             "ptr " ^ destination ^ ", ptr " ^
                             textData ^ ", i64 " ^ textLength)
            val newOffset =
              B.trunc (cx, "bytes.write.newoffset", "i64", endOffset, "i32")
            val () = B.store (cx, "i32", newOffset, slot)
            val () = B.br (cx, doneLabel)
            val () = B.label (cx, doneLabel)
            val final = B.load (cx, "bytes.write.final", "i32", slot)
          in
            { text = final, ty = resultTy, const = false }
          end
      | ("bytes_write_int", [(value, _), (offset, _), (limit, _), (number, _)]) =>
          let
            val data = loadField value 0 "ptr"
            val length = loadField value 1 "i64"
            val validLabel = freshLabel "bytes.write.int.valid"
            val doneLabel = freshLabel "bytes.write.int.done"
            val offset64 =
              B.sext (cx, "bytes.write.int.offset64", "i32", #text offset,
                      "i64")
            val limit64 =
              B.sext (cx, "bytes.write.int.limit64", "i32", #text limit, "i64")
            val remainingLimit =
              B.sub (cx, "bytes.write.int.remaining.limit", "i64", limit64,
                     offset64)
            val remainingArray =
              B.sub (cx, "bytes.write.int.remaining.array", "i64", length,
                     offset64)
            val remainingOk =
              B.icmp (cx, "bytes.write.int.remaining.ok", "sgt", "i64",
                      remainingLimit, "0")
            val remaining =
              B.select (cx, "bytes.write.int.remaining", remainingOk, "i64",
                        remainingLimit, "0")
            val remainingArrayOk =
              B.icmp (cx, "bytes.write.int.remaining.array", "sgt", "i64",
                      remainingArray, "0")
            val remainingMin =
              B.select (cx, "bytes.write.int.remaining.min", remainingArrayOk,
                        "i64", remaining, "0")
            val offsetOk =
              B.icmp (cx, "bytes.write.int.offset.ok", "sge", "i64", offset64,
                      "0")
            val valid =
              B.andb (cx, "bytes.write.int.valid", "i1", offsetOk, remainingOk)
            val validArray =
              B.andb (cx, "bytes.write.int.valid.array", "i1", valid,
                      remainingArrayOk)
            val slot = B.alloca (cx, "bytes.write.int.slot", "i32")
            val () = B.store (cx, "i32", "-2", slot)
            val () = B.condBr (cx, validArray, validLabel, doneLabel)
            val () = B.label (cx, validLabel)
            val destination =
              B.getelementptr (cx, "bytes.write.int.destination", "i8", data,
                               [ ("i64", offset64) ])

            val digits = LlvmIntFmt.emitDigits (cx, 32, #text number)
            val written64 = #length digits
            val fits =
              B.icmp (cx, "bytes.write.int.fits", "slt", "i64", written64,
                      remainingMin)
            val fullSize =
              B.add (cx, "bytes.write.int.full", "i64", written64, "1")
            val copySize =
              B.select (cx, "bytes.write.int.copy", fits, "i64", fullSize,
                        remainingMin)
            val () =
              B.callDiscard (cx, "ptr", "memcpy",
                             "ptr " ^ destination ^ ", ptr " ^ #start digits ^
                             ", i64 " ^ copySize)
            val newOffset64 =
              B.add (cx, "bytes.write.int.newoffset64", "i64", offset64,
                     written64)
            val newOffset =
              B.trunc (cx, "bytes.write.int.newoffset", "i64", newOffset64,
                       "i32")
            val newOffsetFit =
              B.select (cx, "bytes.write.int.newoffset.fit", fits, "i32",
                        newOffset, "-2")
            val () = B.store (cx, "i32", newOffsetFit, slot)
            val () = B.br (cx, doneLabel)
            val () = B.label (cx, doneLabel)
            val final = B.load (cx, "bytes.write.int.final", "i32", slot)
          in
            { text = final, ty = resultTy, const = false }
          end
      | ("recv_into", [(fd, _), (buffer, _), (offset, _), (count, _)]) =>
          transfer ("recv", "64", "recv failed", fd, buffer, offset, count)
      | ("send_from", [(fd, _), (buffer, _), (offset, _), (count, _)]) =>
          transfer ("send", "16448", "send failed", fd, buffer, offset, count)
      | _ => unitValue
    end

end
