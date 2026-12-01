structure LlvmBuiltinString =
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
      val lowerCtor = LlvmCtor.lowerCtor cx
      val lowered =
        List.map
          (fn (argument, consume) =>
            (lowerExpr locals argument, consume))
          arguments
      fun freeAfter (value, consume) =
        if consume then
          Str.drop (cx, #text value)
        else ()

      fun sliceRange (source : value, startIndex : value, stopIndex : value) =
        let
          val data = Str.data (cx, #text source)
          val length = Str.length (cx, #text source)
          val owned = Str.owned (cx, #text source)
          val start64 =
            B.sext (cx, "str.start", "i32", #text startIndex, "i64")
          val stop64 =
            B.sext (cx, "str.stop", "i32", #text stopIndex, "i64")
          val startNeg =
            B.icmp (cx, "str.startneg", "slt", "i64", start64, "0")
          val startLow =
            B.select (cx, "str.startlow", startNeg, "i64", "0", start64)
          val startHigh =
            B.icmp (cx, "str.starthigh", "sgt", "i64", startLow, length)
          val startFinal =
            B.select (cx, "str.startfinal", startHigh, "i64", length,
                      startLow)
          val stopNeg =
            B.icmp (cx, "str.stopneg", "slt", "i64", stop64, "0")
          val stopLow =
            B.select (cx, "str.stoplow", stopNeg, "i64", "0", stop64)
          val stopHigh =
            B.icmp (cx, "str.stophigh", "sgt", "i64", stopLow, length)
          val stopFinal =
            B.select (cx, "str.stopfinal", stopHigh, "i64", length, stopLow)
          val diff =
            B.sub (cx, "str.diff", "i64", stopFinal, startFinal)
          val negative =
            B.icmp (cx, "str.sliceneg", "slt", "i64", diff, "0")
          val sliceLen =
            B.select (cx, "str.slicelen", negative, "i64", "0", diff)
          val sourcePtr =
            B.getelementptr (cx, "str.slicesrc", "i8", data,
                             [("i64", startFinal)])
        in
          { owned = owned, sliceLen = sliceLen, sourcePtr = sourcePtr }
        end

      fun lowerSlice (mayCopy, source, consume, startIndex, stopIndex) =
        let
          val range = sliceRange (source, startIndex, stopIndex)
          val sliceLen = #sliceLen range
          val sourcePtr = #sourcePtr range
          val result =
            if not mayCopy then
              Str.make (cx, sourcePtr, sliceLen, "false")
            else
              let
                val copyLabel = freshLabel "str.slice.copy"
                val viewLabel = freshLabel "str.slice.view"
                val doneLabel = freshLabel "str.slice.done"
                val () = B.condBr (cx, #owned range, copyLabel, viewLabel)
                val () = B.label (cx, copyLabel)
                val size = B.add (cx, "str.slicesize", "i64", sliceLen, "1")
                val memory = allocString size

                val () =
                  B.callDiscard (cx, "ptr", "memcpy",
                                 "ptr " ^ memory ^ ", ptr " ^
                                 sourcePtr ^ ", i64 " ^ sliceLen)
                val endPtr =
                  B.getelementptr (cx, "str.sliceend", "i8", memory,
                                   [("i64", sliceLen)])
                val () = B.store (cx, "i8", "0", endPtr)
                val copy2 = Str.make (cx, memory, sliceLen, "true")
                val () = B.br (cx, doneLabel)
                val () = B.label (cx, viewLabel)
                val view2 = Str.make (cx, sourcePtr, sliceLen, "false")
                val () = B.br (cx, doneLabel)
                val () = B.label (cx, doneLabel)
              in
                B.phi (cx, "str.slice", LlvmTypes.stringTy,
                       [(copy2, copyLabel), (view2, viewLabel)])
              end
          val () = freeAfter (source, consume)
        in
          { text = result, ty = resultTy, const = false }
        end
      fun ioErrorValue text =
        lowerExpr locals (Ir.StringLit (text, Ir.TString))
      fun ioResult constructor argument =
        case resultTy of
          Ir.TData (dataName, _, _) =>
            lowerCtor
              (dataName, constructor, SOME argument, resultTy,
               ref (Ir.Base Ir.Destination))
        | _ => argument
      fun optionValue (constructor, payload) =
        case resultTy of
          Ir.TData (dataName, _, _) =>
            lowerCtor (dataName, constructor, payload, resultTy, ref (Ir.Base Ir.Destination))
        | _ => { text = "zeroinitializer", ty = resultTy, const = true }
      fun cString (value : value) =
        let
          val data = Str.data (cx, #text value)
          val length = Str.length (cx, #text value)
          val size = B.add (cx, "io.pathsize", "i64", length, "1")
          val memory = allocString size

          val () =
            B.callDiscard (cx, "ptr", "memcpy",
                           "ptr " ^ memory ^ ", ptr " ^ data ^
                           ", i64 " ^ length)
          val endPtr =
            B.getelementptr (cx, "io.pathend", "i8", memory,
                             [("i64", length)])
          val () = B.store (cx, "i8", "0", endPtr)
        in
          memory
        end
      fun integerBounds width =
        case width of
          1 => ("-1", "0")
        | 2 => ("-2", "1")
        | 4 => ("-8", "7")
        | 8 => ("-128", "127")
        | 16 => ("-32768", "32767")
        | 32 => ("-2147483648", "2147483647")
        | 64 => ("-9223372036854775808", "9223372036854775807")
        | _ => ("0", "0")
      fun lowerIntToString (width, value) =
        let

          val wideWidth = if width = 64 then 64 else 32
          val wideValue =
            coerce (value, if wideWidth = 64 then Ir.Int 64 else Ir.Int 32)
          val digits = LlvmIntFmt.emitDigits (cx, wideWidth, #text wideValue)
          val size = B.add (cx, "int.str.size", "i64", #length digits, "1")
          val memory = allocString size

          val () =
            B.callDiscard (cx, "ptr", "memcpy",
                           "ptr " ^ memory ^ ", ptr " ^ #start digits ^
                           ", i64 " ^ size)
          val v2 = Str.make (cx, memory, #length digits, "true")
        in
          { text = v2, ty = Ir.TString, const = false }
        end
      fun lowerStringToInt (width, value) =
        let
          val data = Str.data (cx, #text value)
          val length = Str.length (cx, #text value)

          val parsedSlot = B.allocaEntry (cx, "str2int.slot", "i64")
          val slot = allocStack resultTy
          val someLabel = freshLabel "str2int.some"
          val noneLabel = freshLabel "str2int.none"
          val doneLabel = freshLabel "str2int.done"
          val (minimum, maximum) = integerBounds width
          val parsedOk =
            B.call (cx, "str2int.ok", "i1", "yack_parse_int64",
                    "ptr " ^ data ^ ", i64 " ^ length ^ ", ptr " ^
                    parsedSlot)
          val parsed =
            B.load (cx, "str2int.parsed", "i64", parsedSlot)
          val tooLow =
            B.icmp (cx, "str2int.low", "slt", "i64", parsed, minimum)
          val tooHigh =
            B.icmp (cx, "str2int.high", "sgt", "i64", parsed, maximum)
          val outOfRange =
            B.orb (cx, "str2int.range", "i1", tooLow, tooHigh)
          val inRange =
            B.xorb (cx, "str2int.inrange", "i1", outOfRange, "true")
          val validAll =
            B.andb (cx, "str2int.validall", "i1", parsedOk, inRange)
          val converted =
            if width = 64 then parsed
            else
              B.trunc (cx, "str2int.conv", "i64", parsed,
                       "i" ^ Int.toString width)
          val () = B.condBr (cx, validAll, someLabel, noneLabel)
          val () = B.label (cx, someLabel)
          val someValue =
            optionValue
              ( "Some"
              , SOME { text = converted, ty = Ir.Int width, const = false }
              )
          val () = B.store (cx, storageTy resultTy, #text someValue, slot)
          val () = B.br (cx, doneLabel)
          val () = B.label (cx, noneLabel)
          val noneValue = optionValue ("None", NONE)
          val () = B.store (cx, storageTy resultTy, #text noneValue, slot)
          val () = B.br (cx, doneLabel)
          val () = B.label (cx, doneLabel)
          val result =
            B.load (cx, "str2int.result", storageTy resultTy, slot)
        in
          { text = result, ty = resultTy, const = false }
        end

      fun lowerStringToFloat value =
        let
          val data = Str.data (cx, #text value)
          val length = Str.length (cx, #text value)
          val slot = allocStack resultTy
          val someLabel = freshLabel "str2float.some"
          val noneLabel = freshLabel "str2float.none"
          val doneLabel = freshLabel "str2float.done"
          val stackLabel = freshLabel "str2float.stack"
          val heapLabel = freshLabel "str2float.heap"
          val copiedLabel = freshLabel "str2float.copied"
          val buffer = B.allocaEntry (cx, "str2float.buffer", "[64 x i8]")
          val short =
            B.icmp (cx, "str2float.short", "ule", "i64", length, "63")
          val () = B.condBr (cx, short, stackLabel, heapLabel)
          val () = B.label (cx, stackLabel)
          val stackPtr =
            B.getelementptr (cx, "str2float.stackptr", "[64 x i8]", buffer,
                             [("i64", "0"), ("i64", "0")])

          val () =
            B.callDiscard (cx, "ptr", "memcpy",
                           "ptr " ^ stackPtr ^ ", ptr " ^ data ^ ", i64 " ^
                           length)
          val stackEnd =
            B.getelementptr (cx, "str2float.stackend", "i8", stackPtr,
                             [("i64", length)])
          val () = B.store (cx, "i8", "0", stackEnd)
          val () = B.br (cx, copiedLabel)
          val () = B.label (cx, heapLabel)
          val heapPath = cString value
          val () = B.br (cx, copiedLabel)
          val () = B.label (cx, copiedLabel)
          val path =
            B.phi (cx, "str2float.path", "ptr",
                   [(stackPtr, stackLabel), (heapPath, heapLabel)])
          val endSlot = B.allocaEntry (cx, "str2float.endslot", "ptr")
          val parsed =
            B.call (cx, "str2float.parsed", "double", "strtod",
                    "ptr " ^ path ^ ", ptr " ^ endSlot)

          val firstByte = B.load (cx, "str2float.first", "i8", path)
          val firstCode =
            B.zext (cx, "str2float.firstcode", "i8", firstByte, "i32")
          val isSpace =
            B.icmp (cx, "str2float.space", "eq", "i32", firstCode, "32")
          val isControlLow =
            B.icmp (cx, "str2float.ctrllow", "uge", "i32", firstCode, "9")
          val isControlHigh =
            B.icmp (cx, "str2float.ctrlhigh", "ule", "i32", firstCode, "13")
          val isControl =
            B.andb (cx, "str2float.ctrl", "i1", isControlLow, isControlHigh)
          val leadingSpace =
            B.orb (cx, "str2float.leads", "i1", isSpace, isControl)
          val noLeadingSpace =
            B.xorb (cx, "str2float.noleads", "i1", leadingSpace, "true")
          val endPtr = B.load (cx, "str2float.end", "ptr", endSlot)
          val nonEmpty =
            B.icmp (cx, "str2float.nonempty", "ne", "ptr", endPtr, path)
          val expected =
            B.getelementptr (cx, "str2float.expected", "i8", path,
                             [("i64", length)])
          val atEnd =
            B.icmp (cx, "str2float.atend", "eq", "ptr", endPtr, expected)
          val valid =
            B.andb (cx, "str2float.valid", "i1", nonEmpty, atEnd)
          val isNan =
            B.fcmp (cx, "str2float.isnan", "uno", "double", parsed, parsed)
          val tooHigh =
            B.fcmp (cx, "str2float.toohigh", "ogt", "double", parsed,
                    "0x7FEFFFFFFFFFFFFF")
          val tooLow =
            B.fcmp (cx, "str2float.toolow", "olt", "double", parsed,
                    "0xFFEFFFFFFFFFFFFF")
          val outOfRange =
            B.orb (cx, "str2float.range", "i1", tooHigh, tooLow)
          val notNan =
            B.xorb (cx, "str2float.notnan", "i1", isNan, "true")
          val notRange =
            B.xorb (cx, "str2float.notrange", "i1", outOfRange, "true")
          val finite =
            B.andb (cx, "str2float.finite", "i1", notNan, notRange)
          val complete =
            B.andb (cx, "str2float.complete", "i1", noLeadingSpace, finite)
          val validAll =
            B.andb (cx, "str2float.validall", "i1", valid, complete)
          val () = B.condBr (cx, validAll, someLabel, noneLabel)
          val () = B.label (cx, someLabel)
          val someValue =
            optionValue
              ( "Some"
              , SOME { text = parsed, ty = Ir.Float 64, const = false }
              )
          val () = B.store (cx, storageTy resultTy, #text someValue, slot)
          val () = B.br (cx, doneLabel)
          val () = B.label (cx, noneLabel)
          val noneValue = optionValue ("None", NONE)
          val () = B.store (cx, storageTy resultTy, #text noneValue, slot)
          val () = B.br (cx, doneLabel)
          val () = B.label (cx, doneLabel)
          val result =
            B.load (cx, "str2float.result", storageTy resultTy, slot)

          val keepLabel = freshLabel "str2float.keep"
          val freeLabel = freshLabel "str2float.free"
          val freedLabel = freshLabel "str2float.freed"
          val () = B.condBr (cx, short, keepLabel, freeLabel)
          val () = B.label (cx, freeLabel)
          val () = B.callVoid (cx, "yack_free", "ptr " ^ path)
          val () = B.br (cx, freedLabel)
          val () = B.label (cx, keepLabel)
          val () = B.br (cx, freedLabel)
          val () = B.label (cx, freedLabel)
        in
          { text = result, ty = resultTy, const = false }
        end
      fun conversionTarget name =
        if name = "int_to_string" then SOME (true, 32)
        else if name = "string_to_int" then SOME (false, 32)
        else
          let
            fun loop [] = NONE
              | loop (width :: rest) =
                  if name = "int" ^ Int.toString width ^ "_to_string" then
                    SOME (true, width)
                  else if name = "string_to_int" ^ Int.toString width then
                    SOME (false, width)
                  else loop rest
          in
            loop [1, 2, 4, 8, 16, 32, 64]
          end
      val unitValue = { text = "", ty = Ir.Unit, const = true }
    in
      case (name, lowered) of
        ("io.read_file", [(value, consume)]) =>
          let
            val slot = allocStack resultTy
            val path = cString value
            val nullLabel = freshLabel "io.read.null"
            val okLabel = freshLabel "io.read.ok"
            val doneLabel = freshLabel "io.read.done"
            val loopLabel = freshLabel "io.read.loop"
            val growLabel = freshLabel "io.read.grow"
            val checkLabel = freshLabel "io.read.check"
            val finishLabel = freshLabel "io.read.finish"
            val fp =
              B.call (cx, "io.fp", "ptr", "fopen",
                      "ptr " ^ path ^ ", ptr @.mode_rbe")
            val isNull = B.icmp (cx, "io.fpnull", "eq", "ptr", fp, "null")
            val () = B.condBr (cx, isNull, nullLabel, okLabel)
            val () = B.label (cx, nullLabel)
            val errorValue =
              ioResult "Error" (ioErrorValue "cannot read file")
            val () = B.store (cx, llvmTy resultTy, #text errorValue, slot)
            val () = B.br (cx, doneLabel)
            val () = B.label (cx, okLabel)

            val bufferSlot = B.alloca (cx, "io.read.bufslot", "ptr")
            val lengthSlot = B.alloca (cx, "io.read.lenslot", "i64")
            val capacitySlot = B.alloca (cx, "io.read.capslot", "i64")
            val initialMemory = allocString "4096"
            val () = B.store (cx, "ptr", initialMemory, bufferSlot)
            val () = B.store (cx, "i64", "0", lengthSlot)
            val () = B.store (cx, "i64", "4096", capacitySlot)
            val () = B.br (cx, loopLabel)
            val () = B.label (cx, loopLabel)
            val memory = B.load (cx, "io.read.mem", "ptr", bufferSlot)
            val length = B.load (cx, "io.read.len", "i64", lengthSlot)
            val capacity = B.load (cx, "io.read.cap", "i64", capacitySlot)
            val remaining =
              B.sub (cx, "io.read.rem", "i64", capacity, length)
            val destination =
              B.getelementptr (cx, "io.read.dst", "i8", memory,
                               [("i64", length)])
            val count =
              B.call (cx, "io.read.count", "i64", "fread",
                      "ptr " ^ destination ^ ", i64 1, i64 " ^ remaining ^
                      ", ptr " ^ fp)
            val nextLength =
              B.add (cx, "io.read.nextlen", "i64", length, count)
            val () = B.store (cx, "i64", nextLength, lengthSlot)
            val isZero =
              B.icmp (cx, "io.read.zero", "eq", "i64", count, "0")
            val () = B.condBr (cx, isZero, finishLabel, checkLabel)
            val () = B.label (cx, checkLabel)
            val isFull =
              B.icmp (cx, "io.read.full", "eq", "i64", nextLength, capacity)
            val () = B.condBr (cx, isFull, growLabel, loopLabel)
            val () = B.label (cx, growLabel)
            val nextCapacity =
              B.shl (cx, "io.read.nextcap", "i64", capacity, "1")
            val grown = allocString nextCapacity

            val () =
              B.callDiscard (cx, "ptr", "memcpy",
                             "ptr " ^ grown ^ ", ptr " ^ memory ^
                             ", i64 " ^ nextLength)
            val () = B.callVoid (cx, "yack_free", "ptr " ^ memory)
            val () = B.store (cx, "ptr", grown, bufferSlot)
            val () = B.store (cx, "i64", nextCapacity, capacitySlot)
            val () = B.br (cx, loopLabel)
            val () = B.label (cx, finishLabel)

            val () = B.callDiscard (cx, "i32", "fclose", "ptr " ^ fp)
            val finalMemory =
              B.load (cx, "io.read.finalmem", "ptr", bufferSlot)
            val finalLength =
              B.load (cx, "io.read.finallen", "i64", lengthSlot)
            val endPtr =
              B.getelementptr (cx, "io.read.end", "i8", finalMemory,
                               [("i64", finalLength)])
            val () = B.store (cx, "i8", "0", endPtr)
            val v2 = Str.make (cx, finalMemory, finalLength, "true")
            val successValue =
              ioResult "Ok" { text = v2, ty = Ir.TString, const = false }
            val () =
              B.store (cx, llvmTy resultTy, #text successValue, slot)
            val () = B.br (cx, doneLabel)
            val () = B.label (cx, doneLabel)
            val result =
              B.load (cx, "io.read.result", llvmTy resultTy, slot)
            val () = B.callVoid (cx, "yack_free", "ptr " ^ path)
            val () = freeAfter (value, consume)
          in
            { text = result, ty = resultTy, const = false }
          end
      | ("io.read_stdin", []) =>
          let
            val loopLabel = freshLabel "io.stdin.loop"
            val growLabel = freshLabel "io.stdin.grow"
            val doneLabel = freshLabel "io.stdin.done"
            val checkLabel = freshLabel "io.stdin.check"
            val bufferSlot = B.alloca (cx, "io.stdin.bufslot", "ptr")
            val lengthSlot = B.alloca (cx, "io.stdin.lenslot", "i64")
            val capacitySlot = B.alloca (cx, "io.stdin.capslot", "i64")
            val initialMemory = allocString "4096"
            val () = B.store (cx, "ptr", initialMemory, bufferSlot)
            val () = B.store (cx, "i64", "0", lengthSlot)
            val () = B.store (cx, "i64", "4096", capacitySlot)
            val () = B.br (cx, loopLabel)
            val () = B.label (cx, loopLabel)
            val memory = B.load (cx, "io.stdin.mem", "ptr", bufferSlot)
            val length = B.load (cx, "io.stdin.len", "i64", lengthSlot)
            val capacity = B.load (cx, "io.stdin.cap", "i64", capacitySlot)
            val remaining =
              B.sub (cx, "io.stdin.rem", "i64", capacity, length)
            val destination =
              B.getelementptr (cx, "io.stdin.dst", "i8", memory,
                               [("i64", length)])
            val stdin = B.load (cx, "io.stdin.file", "ptr", "@stdin")
            val count =
              B.call (cx, "io.stdin.count", "i64", "fread",
                      "ptr " ^ destination ^ ", i64 1, i64 " ^ remaining ^
                      ", ptr " ^ stdin)
            val nextLength =
              B.add (cx, "io.stdin.nextlen", "i64", length, count)
            val () = B.store (cx, "i64", nextLength, lengthSlot)
            val isZero =
              B.icmp (cx, "io.stdin.zero", "eq", "i64", count, "0")
            val () = B.condBr (cx, isZero, doneLabel, checkLabel)
            val () = B.label (cx, checkLabel)
            val isFull =
              B.icmp (cx, "io.stdin.full", "eq", "i64", nextLength, capacity)
            val () = B.condBr (cx, isFull, growLabel, loopLabel)
            val () = B.label (cx, growLabel)
            val nextCapacity =
              B.shl (cx, "io.stdin.nextcap", "i64", capacity, "1")
            val grown = allocString nextCapacity

            val () =
              B.callDiscard (cx, "ptr", "memcpy",
                             "ptr " ^ grown ^ ", ptr " ^ memory ^
                             ", i64 " ^ nextLength)
            val () = B.callVoid (cx, "yack_free", "ptr " ^ memory)
            val () = B.store (cx, "ptr", grown, bufferSlot)
            val () = B.store (cx, "i64", nextCapacity, capacitySlot)
            val () = B.br (cx, loopLabel)
            val () = B.label (cx, doneLabel)
            val finalMemory =
              B.load (cx, "io.stdin.finalmem", "ptr", bufferSlot)
            val finalLength =
              B.load (cx, "io.stdin.finallen", "i64", lengthSlot)
            val endPtr =
              B.getelementptr (cx, "io.stdin.end", "i8", finalMemory,
                               [("i64", finalLength)])
            val () = B.store (cx, "i8", "0", endPtr)
            val v2 = Str.make (cx, finalMemory, finalLength, "true")
            val successValue = ioResult "Ok" { text = v2, ty = Ir.TString, const = false }
          in
            successValue
          end
      | ("io.write_file", [(pathValue, pathConsume), (content, contentConsume)]) =>
          let
            val slot = allocStack resultTy
            val path = cString pathValue
            val nullLabel = freshLabel "io.write.null"
            val okLabel = freshLabel "io.write.ok"
            val doneLabel = freshLabel "io.write.done"
            val data = Str.data (cx, #text content)
            val length = Str.length (cx, #text content)
            val fp =
              B.call (cx, "io.write.fp", "ptr", "fopen",
                      "ptr " ^ path ^ ", ptr @.mode_wbe")
            val isNull = B.icmp (cx, "io.write.null", "eq", "ptr", fp, "null")
            val () = B.condBr (cx, isNull, nullLabel, okLabel)
            val () = B.label (cx, nullLabel)
            val errorValue =
              ioResult "Error" (ioErrorValue "cannot write file")
            val () = B.store (cx, llvmTy resultTy, #text errorValue, slot)
            val () = B.br (cx, doneLabel)
            val () = B.label (cx, okLabel)

            val () =
              B.callDiscard (cx, "i64", "fwrite",
                             "ptr " ^ data ^ ", i64 1, i64 " ^
                             length ^ ", ptr " ^ fp)

            val () = B.callDiscard (cx, "i32", "fclose", "ptr " ^ fp)
            val successValue = ioResult "Ok" unitValue
            val () =
              B.store (cx, llvmTy resultTy, #text successValue, slot)
            val () = B.br (cx, doneLabel)
            val () = B.label (cx, doneLabel)
            val result =
              B.load (cx, "io.write.result", llvmTy resultTy, slot)
            val () = B.callVoid (cx, "yack_free", "ptr " ^ path)
            val () = freeAfter (pathValue, pathConsume)
            val () = freeAfter (content, contentConsume)
          in
            { text = result, ty = resultTy, const = false }
          end
      | ("string_of_char", [(value, _)]) =>
          let
            val memory = allocString "2"
            val byte =
              B.trunc (cx, "str.char.byte", "i32", #text value, "i8")
            val () = B.store (cx, "i8", byte, memory)
            val endPtr =
              B.getelementptr (cx, "str.char.end", "i8", memory,
                               [("i64", "1")])
            val () = B.store (cx, "i8", "0", endPtr)
            val v2 = Str.make (cx, memory, "1", "true")
          in
            { text = v2, ty = resultTy, const = false }
          end
      | ("string_of_int", [(value, _)]) =>
          lowerIntToString (32, value)
      | ("float_to_string", [(value, _)]) =>
          let
            val lengthSlot = allocStack (Ir.Int 32)
            val buffer = "@yack_fmt_buffer"

            fun attempt (precision, nextLabel) =
              let
                val skipLabel =
                  freshLabel ("str.float.try" ^ Int.toString precision)
                val formatted =
                  B.call (cx, "str.float.g" ^ Int.toString precision, "i32",
                          "snprintf",
                          "ptr " ^ buffer ^ ", i64 64, ptr @.fmt_float_g" ^
                          Int.toString precision ^ ", double " ^ #text value)
                val () = B.store (cx, "i32", formatted, lengthSlot)
                val parsed =
                  B.call (cx, "str.float.p" ^ Int.toString precision,
                          "double", "strtod", "ptr " ^ buffer ^ ", ptr null")
                val same =
                  B.fcmp (cx, "str.float.eq" ^ Int.toString precision, "oeq",
                          "double", parsed, #text value)
                val () = B.condBr (cx, same, nextLabel, skipLabel)
                val () = B.label (cx, skipLabel)
              in
                ()
              end
            val useLabel = freshLabel "str.float.use"
            val _ = attempt (15, useLabel)
            val _ = attempt (16, useLabel)
            val _ = attempt (17, useLabel)

            val () = B.br (cx, useLabel)
            val () = B.label (cx, useLabel)
            val length = B.load (cx, "str.float.len", "i32", lengthSlot)
            val length64 =
              B.sext (cx, "str.float.len64", "i32", length, "i64")
            val size = B.add (cx, "str.float.size", "i64", length64, "1")
            val memory = allocString size

            val () =
              B.callDiscard (cx, "ptr", "memcpy",
                             "ptr " ^ memory ^ ", ptr " ^
                             buffer ^ ", i64 " ^ size)
            val v2 = Str.make (cx, memory, length64, "true")
          in
            { text = v2, ty = resultTy, const = false }
          end
      | ("string_to_float", [(value, _)]) => lowerStringToFloat value
      | ("string_copy", [(value, _)]) =>
          let
            val data = Str.data (cx, #text value)
            val length = Str.length (cx, #text value)
            val size = B.add (cx, "str.copy.size", "i64", length, "1")
            val memory = allocString size

            val () =
              B.callDiscard (cx, "ptr", "memcpy",
                             "ptr " ^ memory ^ ", ptr " ^ data ^
                             ", i64 " ^ length)
            val endPtr =
              B.getelementptr (cx, "str.copy.end", "i8", memory,
                               [("i64", length)])
            val () = B.store (cx, "i8", "0", endPtr)
            val v2 = Str.make (cx, memory, length, "true")
          in
            { text = v2, ty = resultTy, const = false }
          end
      | ("string_length", [(value, consume)]) =>
          let
            val length = Str.length (cx, #text value)
            val length32 = B.trunc (cx, "str.len32", "i64", length, "i32")
            val () = freeAfter (value, consume)
          in
            { text = length32, ty = Ir.Int 32, const = false }
          end
      | (conversionName, [(value, _)]) =>
          (case conversionTarget conversionName of
             SOME (true, width) => lowerIntToString (width, value)
           | SOME (false, width) => lowerStringToInt (width, value)
           | NONE => unitValue)
      | ("string_char_at_unchecked", [(value, consume), (index, _)]) =>
          let
            val abortLabel = freshLabel "str.uoob"
            val okLabel = freshLabel "str.uinbounds"
            val data = Str.data (cx, #text value)
            val index64 =
              B.sext (cx, "str.uindex", "i32", #text index, "i64")
            val length = Str.length (cx, #text value)
            val outside =
              B.icmp (cx, "str.uoutside", "uge", "i64", index64, length)
            val () =
              B.condBrWeights (cx, outside, abortLabel, okLabel, 1, 1048575)
            val () = B.label (cx, abortLabel)
            val () =
              B.callVoid (cx, "yack_abort_bounds",
                          "i64 " ^ index64 ^ ", i64 " ^ length)
            val () = B.unreachable cx
            val () = B.label (cx, okLabel)
            val pointer =
              B.getelementptr (cx, "str.uptr", "i8", data,
                               [("i64", index64)])
            val byte = B.load (cx, "str.ubyte", "i8", pointer)
            val char = B.zext (cx, "str.uchar", "i8", byte, "i32")
            val () = freeAfter (value, consume)
          in
            { text = char, ty = Ir.Int 32, const = false }
          end
      | ("string_char_at", [(value, consume), (index, _)]) =>
          let
            val loadLabel = freshLabel "str.char.load"
            val outLabel = freshLabel "str.char.out"
            val doneLabel = freshLabel "str.char.done"
            val data = Str.data (cx, #text value)
            val length = Str.length (cx, #text value)
            val index64 =
              B.sext (cx, "str.index", "i32", #text index, "i64")
            val negative =
              B.icmp (cx, "str.neg", "slt", "i64", index64, "0")
            val high =
              B.icmp (cx, "str.high", "sge", "i64", index64, length)
            val bad = B.orb (cx, "str.bad", "i1", negative, high)
            val () = B.condBr (cx, bad, outLabel, loadLabel)
            val () = B.label (cx, loadLabel)
            val bytePtr =
              B.getelementptr (cx, "str.byteptr", "i8", data,
                               [("i64", index64)])
            val byte = B.load (cx, "str.byte", "i8", bytePtr)
            val char = B.zext (cx, "str.char", "i8", byte, "i32")
            val () = B.br (cx, doneLabel)
            val () = B.label (cx, outLabel)
            val () = B.br (cx, doneLabel)
            val () = B.label (cx, doneLabel)
            val result =
              B.phi (cx, "str.charcode", "i32",
                     [(char, loadLabel), ("-1", outLabel)])
            val () = freeAfter (value, consume)
          in
            { text = result, ty = Ir.Int 32, const = false }
          end
      | ("string_slice",
         [(value, consume), (startIndex, _), (stopIndex, _)]) =>
          lowerSlice (true, value, consume, startIndex, stopIndex)
      | ("string_slice_view",
         [(value, consume), (startIndex, _), (stopIndex, _)]) =>
          lowerSlice (false, value, consume, startIndex, stopIndex)
      | ("string_find_char_from",
         [(value, consume), (startIndex, _), (needle, _)]) =>
          let
            val data = Str.data (cx, #text value)
            val length = Str.length (cx, #text value)
            val start64 =
              B.sext (cx, "str.findfstart", "i32", #text startIndex, "i64")
            val startNeg =
              B.icmp (cx, "str.findfneg", "slt", "i64", start64, "0")
            val startLow =
              B.select (cx, "str.findflow", startNeg, "i64", "0", start64)
            val startHigh =
              B.icmp (cx, "str.findfhigh", "sgt", "i64", startLow, length)
            val startFinal =
              B.select (cx, "str.findffinal", startHigh, "i64", length,
                        startLow)
            val remaining =
              B.sub (cx, "str.findfremaining", "i64", length, startFinal)
            val search =
              B.getelementptr (cx, "str.findfsearch", "i8", data,
                               [("i64", startFinal)])
            val found =
              B.call (cx, "str.findffound", "ptr", "memchr",
                      "ptr " ^ search ^ ", i32 " ^ #text needle ^ ", i64 " ^
                      remaining)
            val isNull =
              B.icmp (cx, "str.findfnull", "eq", "ptr", found, "null")
            val dataInt =
              B.ptrtoint (cx, "str.findfbase", "ptr", data, "i64")
            val foundInt =
              B.ptrtoint (cx, "str.findfptr", "ptr", found, "i64")
            val offset =
              B.sub (cx, "str.findfoff", "i64", foundInt, dataInt)
            val offset32 =
              B.trunc (cx, "str.findfoff32", "i64", offset, "i32")
            val result =
              B.select (cx, "str.findfresult", isNull, "i32", "-1", offset32)
            val () = freeAfter (value, consume)
          in
            { text = result, ty = Ir.Int 32, const = false }
          end
      | ("string_find_char", [(value, consume), (needle, _)]) =>
          let
            val data = Str.data (cx, #text value)
            val length = Str.length (cx, #text value)
            val found =
              B.call (cx, "str.found", "ptr", "memchr",
                      "ptr " ^ data ^ ", i32 " ^ #text needle ^ ", i64 " ^
                      length)
            val isNull =
              B.icmp (cx, "str.findnull", "eq", "ptr", found, "null")
            val dataInt =
              B.ptrtoint (cx, "str.findbase", "ptr", data, "i64")
            val foundInt =
              B.ptrtoint (cx, "str.findptr", "ptr", found, "i64")
            val offset =
              B.sub (cx, "str.findoff", "i64", foundInt, dataInt)
            val offset32 =
              B.trunc (cx, "str.findoff32", "i64", offset, "i32")
            val result =
              B.select (cx, "str.findresult", isNull, "i32", "-1", offset32)
            val () = freeAfter (value, consume)
          in
            { text = result, ty = Ir.Int 32, const = false }
          end
      | ("print_span",
         [(value, consume), (startIndex, _), (lengthIndex, _)]) =>
          let
            val data = Str.data (cx, #text value)
            val length = Str.length (cx, #text value)
            val start64 =
              B.sext (cx, "str.spanstart", "i32", #text startIndex, "i64")
            val len64 =
              B.sext (cx, "str.spanlength", "i32", #text lengthIndex, "i64")
            val startNeg =
              B.icmp (cx, "str.spanstartneg", "slt", "i64", start64, "0")
            val startLow =
              B.select (cx, "str.spanstartlow", startNeg, "i64", "0",
                        start64)
            val startHigh =
              B.icmp (cx, "str.spanstarthigh", "sgt", "i64", startLow, length)
            val startFinal =
              B.select (cx, "str.spanstartfinal", startHigh, "i64", length,
                        startLow)
            val lenNeg =
              B.icmp (cx, "str.spanlenneg", "slt", "i64", len64, "0")
            val lenLow =
              B.select (cx, "str.spanlenlow", lenNeg, "i64", "0", len64)
            val remaining =
              B.sub (cx, "str.spanremaining", "i64", length, startFinal)
            val lenHigh =
              B.icmp (cx, "str.spanlenhigh", "sgt", "i64", lenLow, remaining)
            val lenFinal =
              B.select (cx, "str.spanlenfinal", lenHigh, "i64", remaining,
                        lenLow)
            val ptr =
              B.getelementptr (cx, "str.spanptr", "i8", data,
                               [("i64", startFinal)])
            val len32 =
              B.trunc (cx, "str.spanlen32", "i64", lenFinal, "i32")

            val () =
              B.callVariadicDiscard (cx, "i32", "(ptr, ...)", "printf",
                                     "ptr @.fmt_span, i32 " ^
                                     len32 ^ ", ptr " ^ ptr)
            val () = freeAfter (value, consume)
          in
            unitValue
          end
      | ("string_eq", [(left, leftConsume), (right, rightConsume)]) =>
          let
            val order = Str.order (cx, #text left, #text right)
            val equal = B.icmp (cx, "str.eq", "eq", "i32", order, "0")
            val () = freeAfter (left, leftConsume)
            val () = freeAfter (right, rightConsume)
          in
            { text = equal, ty = Ir.Bool, const = false }
          end
      | ("string_compare", [(left, leftConsume), (right, rightConsume)]) =>
          let
            val order = Str.order (cx, #text left, #text right)
            val () = freeAfter (left, leftConsume)
            val () = freeAfter (right, rightConsume)
          in
            { text = order, ty = Ir.Int 32, const = false }
          end
      | _ => unitValue
    end

end
