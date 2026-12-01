structure LlvmConcat =
struct
  open LlvmTypes
  structure B = LlvmBuild

  fun lowerConcat (cx : LlvmCtx.t)
    (locals : localEntry list, operands : Ir.expr list,
     resultTy : Ir.ty, site : Ir.site ref) =
    case operands of
      [] => { text = "zeroinitializer", ty = resultTy, const = false }
    | [single] => LlvmCtx.lowerExpr cx locals single
    | _ =>
        let
          val parts =
            List.map
              (fn operand =>
                let
                  val value = LlvmCtx.lowerExpr cx locals operand
                  val data = Str.data (cx, #text value)
                  val length = Str.length (cx, #text value)

                  val owned =
                    case LlvmLocal.irType cx operand of
                      Ir.TBorrow (Ir.TString, _) => "false"
                    | _ => Str.owned (cx, #text value)
                in
                  (data, length, owned)
                end)
              operands
          fun totalLength ([], accumulated) = accumulated
            | totalLength ((_, length, _) :: rest, accumulated) =
                let
                  val next =
                    B.add (cx, "concat.total", "i64", accumulated, length)
                in
                  totalLength (rest, next)
                end
          val total = totalLength (parts, "0")
          val size = B.add (cx, "concat.size", "i64", total, "1")

          val (data0, length0, owned0, rest) =
            case parts of
              (data0, length0, owned0) :: rest =>
                (data0, length0, owned0, rest)
            | [] => raise Fail "llvm_concat: empty parts"

          fun copyParts memory ([], offset) = offset
            | copyParts memory ((data, length, _) :: more, offset) =
                let
                  val destination =
                    B.getelementptr (cx, "concat.dst", "i8", memory,
                                     [("i64", offset)])
                  val _ =
                    B.callDiscard (cx, "ptr", "memcpy",
                                   "ptr " ^ destination ^ ", ptr " ^
                                   data ^ ", i64 " ^ length)
                  val next = B.add (cx, "concat.offset", "i64", offset, length)
                in
                  copyParts memory (more, next)
                end

          fun freeParts [] = ()
            | freeParts ((data, _, owned) :: more) =
                let
                  val freeLabel = LlvmEmit.freshLabel cx "concat.free"
                  val doneLabel = LlvmEmit.freshLabel cx "concat.freed"
                  val _ = B.condBr (cx, owned, freeLabel, doneLabel)
                  val _ = B.label (cx, freeLabel)
                  val _ = B.callVoid (cx, "yack_free", "ptr " ^ data)
                  val _ = B.br (cx, doneLabel)
                  val _ = B.label (cx, doneLabel)
                in
                  freeParts more
                end

          fun finish memory =
            let
              val endPtr =
                B.getelementptr (cx, "concat.end", "i8", memory,
                                 [("i64", total)])
              val _ = B.store (cx, "i8", "0", endPtr)
            in
              Str.make (cx, memory, total, "true")
            end

          val growable =
            #stackMode cx andalso Ir.baseSite (!site) <> Ir.NativeStack

          val value =
            if growable then
              let
                val region = LlvmLocal.regionForSite cx (!site)
                val roundedOld =
                  B.add (cx, "concat.old.round", "i64", length0, "16")
                val roundedOld =
                  B.andb (cx, "concat.old.rounded", "i64", roundedOld, "-16")
                val roundedNew =
                  B.add (cx, "concat.new.round", "i64", size, "15")
                val roundedNew =
                  B.andb (cx, "concat.new.rounded", "i64", roundedNew, "-16")
                val tryLabel = LlvmEmit.freshLabel cx "concat.tryextend"
                val growLabel = LlvmEmit.freshLabel cx "concat.inplace"
                val freshLabel = LlvmEmit.freshLabel cx "concat.fresh"
                val joinLabel = LlvmEmit.freshLabel cx "concat.join"
                val _ = B.condBr (cx, owned0, tryLabel, freshLabel)
                val _ = B.label (cx, tryLabel)
                val canExtend =
                  B.call (cx, "concat.canextend", "i1", "yack_region_extend",
                          "ptr " ^ region ^ ", ptr " ^ data0 ^ ", i64 " ^
                          roundedOld ^ ", i64 " ^ roundedNew)
                val _ = B.condBr (cx, canExtend, growLabel, freshLabel)
                val _ = B.label (cx, growLabel)
                val grown = finish data0
                val _ = copyParts data0 (rest, length0)
                val _ = freeParts rest

                val growEnd = LlvmEmit.freshLabel cx "concat.inplace.end"
                val _ = B.br (cx, growEnd)
                val _ = B.label (cx, growEnd)
                val _ = B.br (cx, joinLabel)
                val _ = B.label (cx, freshLabel)
                val freshMem = LlvmLocal.allocStringForSite cx (!site) size
                val fresh = finish freshMem
                val _ = copyParts freshMem (parts, "0")
                val _ = freeParts parts
                val freshEnd = LlvmEmit.freshLabel cx "concat.fresh.end"
                val _ = B.br (cx, freshEnd)
                val _ = B.label (cx, freshEnd)
                val _ = B.br (cx, joinLabel)
                val _ = B.label (cx, joinLabel)
              in
                B.phi (cx, "concat.str", LlvmTypes.stringTy,
                       [(grown, growEnd), (fresh, freshEnd)])
              end
            else

              let
                val depth =
                  B.loadAligned (cx, "concat.depth", "i64",
                                 "@yack_arena_depth", "8")
                val idle = B.icmp (cx, "concat.idle", "eq", "i64", depth, "0")
                val doGrow = B.andb (cx, "concat.grow", "i1", owned0, idle)
                val free0 = B.xorb (cx, "concat.free0", "i1", owned0, doGrow)
                val growLabel = LlvmEmit.freshLabel cx "concat.grow"
                val copyLabel = LlvmEmit.freshLabel cx "concat.copy"
                val joinLabel = LlvmEmit.freshLabel cx "concat.join"
                val _ = B.condBr (cx, doGrow, growLabel, copyLabel)
                val _ = B.label (cx, growLabel)
                val grown =
                  B.call (cx, "concat.grown", "ptr", "yack_realloc",
                          "ptr " ^ data0 ^ ", i64 " ^ length0 ^
                          ", i64 " ^ size)
                val _ = B.br (cx, joinLabel)
                val _ = B.label (cx, copyLabel)
                val fresh0 =
                  B.call (cx, "concat.fresh", "ptr", "yack_string_alloc",
                          "i64 " ^ size)

                val _ =
                  B.callDiscard (cx, "ptr", "memcpy",
                                 "ptr " ^ fresh0 ^ ", ptr " ^
                                 data0 ^ ", i64 " ^ length0)
                val _ = B.br (cx, joinLabel)
                val _ = B.label (cx, joinLabel)
                val memory =
                  B.phi (cx, "concat.mem", "ptr",
                         [(grown, growLabel), (fresh0, copyLabel)])
                val v = finish memory
                val _ = copyParts memory (rest, length0)
                val _ = freeParts ((data0, length0, free0) :: rest)
              in
                v
              end
        in
          { text = value, ty = resultTy, const = false }
        end
end
