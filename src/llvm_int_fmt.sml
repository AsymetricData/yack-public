structure LlvmIntFmt =
struct
  structure B = LlvmBuild

  val bufferTy = "[24 x i8]"
  val bufferBytes = 24

  fun bytePointer (cx : LlvmCtx.t, prefix, buffer, index) =
    B.getelementptr (cx, prefix, bufferTy, buffer,
                     [ ("i64", "0"), ("i64", index) ])

  fun emitDigits (cx : LlvmCtx.t, width : int, value : string) =
    let
      val digitTy = if width = 64 then "i64" else "i32"
      val negative =
        B.icmp (cx, "int.fmt.negative", "slt", digitTy, value, "0")
      val magnitude =
        if width = 64 then
          let
            val negated = B.sub (cx, "int.fmt.negated", "i64", "0", value)
          in
            B.select (cx, "int.fmt.magnitude", negative, "i64", negated,
                      value)
          end
        else
          let
            val extended =
              B.sext (cx, "int.fmt.extended", "i32", value, "i64")
            val negated = B.sub (cx, "int.fmt.negated", "i64", "0", extended)
          in
            B.select (cx, "int.fmt.magnitude", negative, "i64", negated,
                      extended)
          end
      val buffer = B.allocaEntry (cx, "int.fmt.buf", bufferTy)
      val indexSlot = B.allocaEntry (cx, "int.fmt.index", "i64")
      val magnitudeSlot = B.allocaEntry (cx, "int.fmt.magnitude", "i64")
      val last = Int.toString (bufferBytes - 1)
      val () = B.store (cx, "i8", "0", bytePointer (cx, "int.fmt.nul", buffer, last))
      val () = B.store (cx, "i64", last, indexSlot)
      val () = B.store (cx, "i64", magnitude, magnitudeSlot)
      val loopLabel = LlvmEmit.freshLabel cx "int.fmt.loop"
      val doneLabel = LlvmEmit.freshLabel cx "int.fmt.done"
      val () = B.br (cx, loopLabel)
      val () = B.label (cx, loopLabel)
      val current = B.load (cx, "int.fmt.current", "i64", magnitudeSlot)
      val quotient = B.udiv (cx, "int.fmt.quotient", "i64", current, "10")
      val remainder = B.urem (cx, "int.fmt.remainder", "i64", current, "10")
      val digit64 = B.add (cx, "int.fmt.digit64", "i64", remainder, "48")
      val digit = B.trunc (cx, "int.fmt.digit", "i64", digit64, "i8")
      val index = B.load (cx, "int.fmt.index.value", "i64", indexSlot)
      val next = B.sub (cx, "int.fmt.next", "i64", index, "1")
      val () = B.store (cx, "i64", next, indexSlot)
      val () = B.store (cx, "i8", digit,
                        bytePointer (cx, "int.fmt.digitp", buffer, next))
      val () = B.store (cx, "i64", quotient, magnitudeSlot)
      val finished =
        B.icmp (cx, "int.fmt.finished", "eq", "i64", quotient, "0")
      val () = B.condBr (cx, finished, doneLabel, loopLabel)
      val () = B.label (cx, doneLabel)
      val startIndex = B.load (cx, "int.fmt.start", "i64", indexSlot)
      val signLabel = LlvmEmit.freshLabel cx "int.fmt.sign"
      val readyLabel = LlvmEmit.freshLabel cx "int.fmt.ready"
      val () = B.condBr (cx, negative, signLabel, readyLabel)
      val () = B.label (cx, signLabel)
      val signedStart = B.sub (cx, "int.fmt.signed.start", "i64", startIndex, "1")
      val () = B.store (cx, "i8", "45",
                        bytePointer (cx, "int.fmt.signp", buffer, signedStart))
      val () = B.br (cx, readyLabel)
      val () = B.label (cx, readyLabel)
      val start = B.phi (cx, "int.fmt.result.start", "i64",
                         [ (startIndex, doneLabel)
                         , (signedStart, signLabel) ])
      val length = B.sub (cx, "int.fmt.length", "i64", last, start)
    in
      { start = bytePointer (cx, "int.fmt.result.pointer", buffer, start)
      , length = length
      }
    end
end
