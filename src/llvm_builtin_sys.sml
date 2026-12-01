structure LlvmBuiltinSys =
struct
  open LlvmTypes
  structure B = LlvmBuild

  fun threadValueEntry (cx : LlvmCtx.t, ty : Ir.ty) =
    let
      val llvmResult = llvmTy ty
      val entries = #threadValueEntries cx
    in
      case List.find (fn (_, key, _) => key = llvmResult) (!entries) of
        SOME (name, _, _) => name
      | NONE =>
          let
            val name =
              "yack_thread_value_entry." ^ Int.toString (List.length (!entries))
          in
            entries := (name, llvmResult, ty) :: !entries;
            name
          end
    end

  fun emitThreadValueEntry (cx : LlvmCtx.t, (name, llvmResult, _)) =
    let
      val _ = LlvmClosure.beginAdapter (cx, name)
      val _ = B.raw (cx, "define ptr @" ^ name ^ "(ptr %ctx) {")
      val _ = B.label (cx, "entry")

      val code = B.load (cx, "thread.entry.code", "ptr", "%ctx")
      val blockPointer =
        B.getelementptr (cx, "thread.entry.blockp", "i8", "%ctx",
                         [("i64", "8")])
      val block = B.load (cx, "thread.entry.block", "ptr", blockPointer)
      val _ = B.callVoid (cx, "free", "ptr %ctx")
      val value =
        B.callValue (cx, "thread.entry.value", llvmResult, code,
                     "ptr " ^ block)
      val oomLabel = LlvmEmit.freshLabel cx "thread.entry.oom"
      val storeLabel = LlvmEmit.freshLabel cx "thread.entry.store"
      val size = B.storageSize (cx, "thread.entry.size", llvmResult)
      val slot =
        B.mallocOrAbort (cx, "thread.entry.slot", size, oomLabel, storeLabel)
      val _ = B.label (cx, oomLabel)
      val _ = B.callVoid (cx, "yack_abort_msg", "ptr @.yack_msg_oom")
      val _ = B.unreachable (cx)
      val _ = B.label (cx, storeLabel)
      val _ = B.store (cx, llvmResult, value, slot)

      val _ = B.callVoid (cx, "yack_cell_thread_exit", "")
      val _ = B.ret (cx, "ptr", slot)
    in
      LlvmClosure.endAdapter cx
    end

  fun emitThreadValueEntries (cx : LlvmCtx.t) =
    List.app (fn entry => emitThreadValueEntry (cx, entry))
             (List.rev (!(#threadValueEntries cx)))

  fun lower (cx : LlvmCtx.t) (locals, name, arguments, resultTy) =
let
  val freshLabel = LlvmEmit.freshLabel cx
  val lowerExpr = LlvmCtx.lowerExpr cx
  val allocString = LlvmLocal.allocStringForSite cx (Ir.Base Ir.Current)
  val stackMode = #stackMode cx
  val enterArena = LlvmLocal.enterArena cx
  val leaveArena = LlvmRoot.leaveArena cx
  val arenaMark = LlvmLocal.arenaMark cx
  val arenaRelease = LlvmLocal.arenaRelease cx
  val lowered = List.map (lowerExpr locals) arguments
      val result = fn text => { text = text, ty = resultTy, const = false }
      val headerTy = "{ ptr, i64, i64, ptr }"

      fun stringData (value : value) =
        Str.data (cx, #text value)

      fun makeString pointer length =
        let
          val v2 = Str.make (cx, pointer, length, "true")
        in
          { text = v2, ty = resultTy, const = false }
        end

      fun loadArrayField value index storage =
        let
          val pointer =
            B.getelementptr (cx, "sys.fieldp", headerTy, #text value,
                             [ ("i32", "0"), ("i32", Int.toString index) ])
          val loaded = B.load (cx, "sys.field", storage, pointer)
        in
          loaded
        end

      fun rawTransfer (callee, flags, fd, data, length, offset, count) =
        let
          val validLabel = freshLabel "sys.raw.valid"
          val doneLabel = freshLabel "sys.raw.done"
          val slot = B.alloca (cx, "sys.raw.slot", "i32")
          val () = B.store (cx, "i32", "-2", slot)
          val offset64 =
            B.sext (cx, "sys.raw.offset64", "i32", #text offset, "i64")
          val count64 =
            B.sext (cx, "sys.raw.count64", "i32", #text count, "i64")
          val offsetOk =
            B.icmp (cx, "sys.raw.offset.ok", "sge", "i64", offset64, "0")
          val countOk =
            B.icmp (cx, "sys.raw.count.ok", "sge", "i64", count64, "0")
          val endOffset =
            B.add (cx, "sys.raw.end", "i64", offset64, count64)
          val endOk =
            B.icmp (cx, "sys.raw.end.ok", "sle", "i64", endOffset, length)
          val valid1 =
            B.andb (cx, "sys.raw.valid1", "i1", offsetOk, countOk)
          val valid = B.andb (cx, "sys.raw.valid", "i1", valid1, endOk)
          val () = B.condBr (cx, valid, validLabel, doneLabel)
          val () = B.label (cx, validLabel)
          val destination =
            B.getelementptr (cx, "sys.raw.destination", "i8", data,
                             [ ("i64", offset64) ])
          val transferred =
            B.call (cx, "sys.raw.transferred", "i64", callee,
                    "i32 " ^ #text fd ^ ", ptr " ^ destination ^
                    ", i64 " ^ count64 ^ ", i32 " ^ flags)
          val transferred32 =
            B.trunc (cx, "sys.raw.transferred32", "i64", transferred, "i32")
          val () = B.store (cx, "i32", transferred32, slot)
          val () = B.br (cx, doneLabel)
          val () = B.label (cx, doneLabel)
          val final = B.load (cx, "sys.raw.final", "i32", slot)
        in
          result final
        end

      fun sockaddr (port, address) =
        let
          val slot = B.allocaArray (cx, "sys.sockaddr", "i8", "16")
          val familyPtr =
            B.getelementptr (cx, "sys.familyp", "i8", slot,
                             [ ("i64", "0") ])
          val () = B.store (cx, "i16", "2", familyPtr)
          val port16 = B.trunc (cx, "sys.port16", "i32", #text port, "i16")
          val portNet =
            B.call (cx, "sys.portnet", "i16", "htons", "i16 " ^ port16)
          val portPtr =
            B.getelementptr (cx, "sys.portp", "i8", slot, [ ("i64", "2") ])
          val () = B.store (cx, "i16", portNet, portPtr)
          val addressNet =
            B.call (cx, "sys.addressnet", "i32", "htonl",
                    "i32 " ^ Int.toString address)
          val addressPtr =
            B.getelementptr (cx, "sys.addressp", "i8", slot,
                             [ ("i64", "4") ])
          val () = B.store (cx, "i32", addressNet, addressPtr)
          val zeroPtr =
            B.getelementptr (cx, "sys.zerop", "i8", slot, [ ("i64", "8") ])
          val () = B.store (cx, "i64", "0", zeroPtr)
        in
          slot
        end

      fun bindTo (address, fd, port) =
        let
          val sa = sockaddr (port, address)
          val reg =
            B.call (cx, "sys.bind", "i32", "bind",
                    "i32 " ^ #text fd ^ ", ptr " ^ sa ^ ", i32 16")
        in
          result reg
        end

      fun epollControl (operation, epfd, fd, events, tokenValue) =
        let
          val event = B.allocaArray (cx, "sys.epoll.event", "i8", "12")
          val eventsPtr =
            B.getelementptr (cx, "sys.epoll.eventsp", "i8", event,
                             [ ("i64", "0") ])
          val () = B.store (cx, "i32", #text events, eventsPtr)
          val token =
            B.sext (cx, "sys.epoll.token", "i32", #text tokenValue, "i64")
          val dataPtr =
            B.getelementptr (cx, "sys.epoll.datap", "i8", event,
                             [ ("i64", "4") ])
          val () = B.storeAligned (cx, "i64", token, dataPtr, "1")
          val reg =
            B.call (cx, "sys.epoll.ctl", "i32", "epoll_ctl",
                    "i32 " ^ #text epfd ^ ", i32 " ^
                    Int.toString operation ^ ", i32 " ^ #text fd ^
                    ", ptr " ^ event)
        in
          result reg
        end
    in
      if String.isPrefix "extern:" name then
        lowerExtern cx (name, lowered, resultTy)
      else if name = "extern_view" then
        lowerExternView cx (lowered, resultTy)
      else if name = "extern_view_ptr" then
        lowerExternViewPtr cx (lowered, resultTy)
      else if name = "c_ptr.of_int" then
        let
          val value =
            case lowered of
              argument :: _ => argument
            | [] => { text = "0", ty = Ir.Int 64, const = true }
          val reg =
            B.inttoptr (cx, "cptr.of_int", "i64", #text value, "ptr")
        in
          { text = reg, ty = resultTy, const = false }
        end
      else if name = "c_ptr.is_null" then
        let
          val value =
            case lowered of
              argument :: _ => argument
            | [] => { text = "null", ty = Ir.TCPtr, const = true }
          val reg =
            B.icmp (cx, "cptr.is_null", "eq", "ptr", #text value, "null")
        in
          { text = reg, ty = resultTy, const = false }
        end
      else
      case (name, lowered) of
        ("sys.socket_tcp", []) =>
          let val reg = B.call (cx, "sys.socket", "i32", "socket",
                                "i32 2, i32 524289, i32 0")
          in
            result reg
          end
      | ("sys.reuseaddr", [fd]) =>
          let
            val oneSlot = B.alloca (cx, "sys.reuseaddr.slot", "i32")
            val () = B.store (cx, "i32", "1", oneSlot)
            val reg =
              B.call (cx, "sys.reuseaddr", "i32", "setsockopt",
                      "i32 " ^ #text fd ^ ", i32 1, i32 2, ptr " ^ oneSlot ^
                      ", i32 4")
          in
            result reg
          end
      | ("sys.reuseport", [fd]) =>
          let
            val oneSlot = B.alloca (cx, "sys.reuseport.slot", "i32")
            val () = B.store (cx, "i32", "1", oneSlot)
            val reg =
              B.call (cx, "sys.reuseport", "i32", "setsockopt",
                      "i32 " ^ #text fd ^ ", i32 1, i32 15, ptr " ^ oneSlot ^
                      ", i32 4")
          in
            result reg
          end
      | ("sys.nodelay", [fd]) =>
          let
            val oneSlot = B.alloca (cx, "sys.nodelay.slot", "i32")
            val () = B.store (cx, "i32", "1", oneSlot)
            val reg =
              B.call (cx, "sys.nodelay", "i32", "setsockopt",
                      "i32 " ^ #text fd ^ ", i32 6, i32 1, ptr " ^ oneSlot ^
                      ", i32 4")
          in
            result reg
          end
      | ("sys.bind_any", [fd, port]) => bindTo (0, fd, port)
      | ("sys.listen", [fd, backlog]) =>
          let val reg = B.call (cx, "sys.listen", "i32", "listen",
                                "i32 " ^ #text fd ^ ", i32 " ^ #text backlog)
          in
            result reg
          end
      | ("sys.accept", [fd]) =>
          let val reg = B.call (cx, "sys.accept", "i32", "accept4",
                                "i32 " ^ #text fd ^
                                ", ptr null, ptr null, i32 524288")
          in
            result reg
          end
      | ("sys.connect_loopback", [fd, port]) =>
          let
            val sa = sockaddr (port, 2130706433)
            val reg =
              B.call (cx, "sys.connect", "i32", "connect",
                      "i32 " ^ #text fd ^ ", ptr " ^ sa ^ ", i32 16")
          in
            result reg
          end
      | ("sys.local_port", [fd]) =>
          let
            val slot = B.allocaArray (cx, "sys.sockaddr", "i8", "16")
            val lengthPtr = B.alloca (cx, "sys.socklenp", "i32")
            val () = B.store (cx, "i32", "16", lengthPtr)
            val reg =
              B.call (cx, "sys.getsockname", "i32", "getsockname",
                      "i32 " ^ #text fd ^ ", ptr " ^ slot ^ ", ptr " ^
                      lengthPtr)
            val portSlot = B.alloca (cx, "sys.portslot", "i32")
            val () = B.store (cx, "i32", "-1", portSlot)
            val ok = B.icmp (cx, "sys.port.ok", "sge", "i32", reg, "0")
            val okLabel = freshLabel "sys.port.ok"
            val doneLabel = freshLabel "sys.port.done"
            val () = B.condBr (cx, ok, okLabel, doneLabel)
            val () = B.label (cx, okLabel)
            val portPtr =
              B.getelementptr (cx, "sys.portp", "i8", slot, [ ("i64", "2") ])
            val port16 = B.load (cx, "sys.port16", "i16", portPtr)
            val portHost =
              B.call (cx, "sys.porthost", "i16", "ntohs", "i16 " ^ port16)
            val port32 = B.zext (cx, "sys.port32", "i16", portHost, "i32")
            val () = B.store (cx, "i32", port32, portSlot)
            val () = B.br (cx, doneLabel)
            val () = B.label (cx, doneLabel)
            val finalPort = B.load (cx, "sys.port", "i32", portSlot)
          in
            result finalPort
          end
      | ("sys.close", [fd]) =>
          let val reg = B.call (cx, "sys.close", "i32", "close",
                                "i32 " ^ #text fd)
          in
            result reg
          end
      | ("sys.set_nonblocking", [fd]) =>
          let
            val flags =
              B.call (cx, "sys.fcntl.flags", "i32", "fcntl",
                      "i32 " ^ #text fd ^ ", i32 3, i32 0")
            val newFlags = B.orb (cx, "sys.fcntl.newflags", "i32", flags, "2048")
            val reg =
              B.call (cx, "sys.fcntl", "i32", "fcntl",
                      "i32 " ^ #text fd ^ ", i32 4, i32 " ^ newFlags)
          in
            result reg
          end
      | ("sys.epoll_create", []) =>
          let val reg = B.call (cx, "sys.epoll", "i32", "epoll_create1",
                                "i32 524288")
          in
            result reg
          end
      | ("sys.epoll_add", [epfd, fd, events]) =>
          epollControl (1, epfd, fd, events, fd)
      | ("sys.epoll_add_token", [epfd, fd, events, token]) =>
          epollControl (1, epfd, fd, events, token)
      | ("sys.epoll_mod_token", [epfd, fd, events, token]) =>
          epollControl (3, epfd, fd, events, token)
      | ("sys.epoll_del", [epfd, fd]) =>
          let val zero = { text = "0", ty = Ir.Int 32, const = true } in
            epollControl (2, epfd, fd, zero, fd)
          end
      | ("sys.epoll_wait",
         [epfd, fds, events, maxEvents, timeout]) =>
          let
            val zeroLabel = freshLabel "sys.epoll.zero"
            val waitLabel = freshLabel "sys.epoll.wait"
            val waitDoneLabel = freshLabel "sys.epoll.waitdone"
            val emptyLabel = freshLabel "sys.epoll.empty"
            val loopLabel = freshLabel "sys.epoll.loop"
            val bodyLabel = freshLabel "sys.epoll.body"
            val doneLabel = freshLabel "sys.epoll.done"
            val fdsData =
              B.getelementptr (cx, "sys.epoll.fds", headerTy, #text fds,
                               [ ("i32", "0"), ("i32", "0") ])
            val fdsDataPtr =
              B.load (cx, "sys.epoll.fds.load", "ptr", fdsData)
            val fdsLength =
              B.getelementptr (cx, "sys.epoll.fdslen", headerTy, #text fds,
                               [ ("i32", "0"), ("i32", "1") ])
            val fdsLen =
              B.load (cx, "sys.epoll.fdslen.load", "i64", fdsLength)
            val eventData =
              B.getelementptr (cx, "sys.epoll.events", headerTy, #text events,
                               [ ("i32", "0"), ("i32", "0") ])
            val eventDataPtr =
              B.load (cx, "sys.epoll.events.load", "ptr", eventData)
            val eventLength =
              B.getelementptr (cx, "sys.epoll.eventslen", headerTy,
                               #text events,
                               [ ("i32", "0"), ("i32", "1") ])
            val eventLen =
              B.load (cx, "sys.epoll.eventslen.load", "i64", eventLength)
            val max64 =
              B.sext (cx, "sys.epoll.max64", "i32", #text maxEvents, "i64")
            val le1 = B.icmp (cx, "sys.epoll.le1", "sle", "i64", max64, "64")
            val limit1 =
              B.select (cx, "sys.epoll.limit1", le1, "i64", max64, "64")
            val le2 =
              B.icmp (cx, "sys.epoll.le2", "sle", "i64", limit1, fdsLen)
            val limit2 =
              B.select (cx, "sys.epoll.limit2", le2, "i64", limit1, fdsLen)
            val le3 =
              B.icmp (cx, "sys.epoll.le3", "sle", "i64", limit2, eventLen)
            val limit3 =
              B.select (cx, "sys.epoll.limit3", le3, "i64", limit2,
                        eventLen)
            val limit32 =
              B.trunc (cx, "sys.epoll.limit32", "i64", limit3, "i32")
            val nonPositive =
              B.icmp (cx, "sys.epoll.nonpositive", "sle", "i32", limit32, "0")
            val resultSlot = B.alloca (cx, "sys.epoll.resultslot", "i32")
            val buffer = B.allocaArray (cx, "sys.epoll.buffer", "i8", "768")
            val () =
              B.condBr (cx, nonPositive, zeroLabel, waitLabel)
            val () = B.label (cx, zeroLabel)
            val () = B.store (cx, "i32", "0", resultSlot)
            val () = B.br (cx, doneLabel)
            val () = B.label (cx, waitLabel)
            val count =
              B.call (cx, "sys.epoll.count", "i32", "epoll_wait",
                      "i32 " ^ #text epfd ^ ", ptr " ^ buffer ^ ", i32 " ^
                      limit32 ^ ", i32 " ^ #text timeout)
            val () = B.store (cx, "i32", count, resultSlot)
            val () = B.br (cx, waitDoneLabel)
            val () = B.label (cx, waitDoneLabel)
            val indexSlot = B.alloca (cx, "sys.epoll.indexslot", "i64")
            val () = B.store (cx, "i64", "0", indexSlot)
            val () = B.br (cx, loopLabel)
            val () = B.label (cx, loopLabel)
            val index = B.load (cx, "sys.epoll.index", "i64", indexSlot)
            val count64 =
              B.sext (cx, "sys.epoll.count64", "i32", count, "i64")
            val condition =
              B.icmp (cx, "sys.epoll.condition", "slt", "i64", index,
                      count64)
            val () = B.condBr (cx, condition, bodyLabel, emptyLabel)
            val () = B.label (cx, bodyLabel)
            val offset = B.mul (cx, "sys.epoll.offset", "i64", index, "12")
            val base =
              B.getelementptr (cx, "sys.epoll.base", "i8", buffer,
                               [ ("i64", offset) ])
            val eventPtr =
              B.getelementptr (cx, "sys.epoll.eventptr", "i8", base,
                               [ ("i64", "0") ])
            val eventValue = B.load (cx, "sys.epoll.eventvalue", "i32", eventPtr)
            val tokenPtr =
              B.getelementptr (cx, "sys.epoll.tokenptr", "i8", base,
                               [ ("i64", "4") ])
            val tokenValue =
              B.loadAligned (cx, "sys.epoll.tokenvalue", "i64", tokenPtr, "1")
            val fd32 =
              B.trunc (cx, "sys.epoll.fd32", "i64", tokenValue, "i32")
            val fdSlot =
              B.getelementptr (cx, "sys.epoll.fdslot", "i32", fdsDataPtr,
                               [ ("i64", index) ])
            val () = B.store (cx, "i32", fd32, fdSlot)
            val eventSlot =
              B.getelementptr (cx, "sys.epoll.eventslot", "i32", eventDataPtr,
                               [ ("i64", index) ])
            val () = B.store (cx, "i32", eventValue, eventSlot)
            val next = B.add (cx, "sys.epoll.next", "i64", index, "1")
            val () = B.store (cx, "i64", next, indexSlot)
            val () = B.br (cx, loopLabel)
            val () = B.label (cx, emptyLabel)
            val () = B.br (cx, doneLabel)
            val () = B.label (cx, doneLabel)
            val finalCount = B.load (cx, "sys.epoll.final", "i32", resultSlot)
          in
            result finalCount
          end
      | ("sys.recv_into_raw", [fd, buffer, offset, count]) =>
          let
            val data = loadArrayField buffer 0 "ptr"
            val length = loadArrayField buffer 1 "i64"
          in
            rawTransfer ("recv", "64", fd, data, length, offset, count)
          end
      | ("sys.send_string_raw", [fd, value, offset, count]) =>
          let
            val data = Str.data (cx, #text value)
            val length = Str.length (cx, #text value)
          in
            rawTransfer ("send", "16448", fd, data, length, offset, count)
          end
      | ("sys.sendv_strings_raw",
         [fd, first, firstOffset, firstCount, second, secondOffset,
          secondCount]) =>
          let

            val firstData = Str.data (cx, #text first)
            val firstLength = Str.length (cx, #text first)
            val secondData = Str.data (cx, #text second)
            val secondLength = Str.length (cx, #text second)
            fun clamp (prefix, data, strLength, offset, count) =
              let
                val off0 =
                  B.sext (cx, prefix ^ ".off", "i32", #text offset, "i64")
                val cnt0 =
                  B.sext (cx, prefix ^ ".cnt", "i32", #text count, "i64")
                val offNeg = B.icmp (cx, prefix ^ ".offneg", "slt", "i64",
                                     off0, "0")
                val off = B.select (cx, prefix ^ ".offc", offNeg, "i64",
                                    "0", off0)
                val cntNeg = B.icmp (cx, prefix ^ ".cntneg", "slt", "i64",
                                     cnt0, "0")
                val cnt = B.select (cx, prefix ^ ".cntc", cntNeg, "i64",
                                    "0", cnt0)
                val endPos0 = B.add (cx, prefix ^ ".end0", "i64", off, cnt)
                val endOver = B.icmp (cx, prefix ^ ".endover", "sgt", "i64",
                                      endPos0, strLength)
                val endPos = B.select (cx, prefix ^ ".endc", endOver, "i64",
                                       strLength, endPos0)
                val below = B.icmp (cx, prefix ^ ".below", "slt", "i64",
                                    endPos, off)
                val len0 = B.sub (cx, prefix ^ ".len0", "i64", endPos, off)
                val len = B.select (cx, prefix ^ ".lenc", below, "i64",
                                    "0", len0)
                val base = B.getelementptr (cx, prefix ^ ".basep", "i8",
                                            data, [ ("i64", off) ])
              in
                (base, len)
              end
            val (firstBase, firstLen) =
              clamp ("sendv.a", firstData, firstLength, firstOffset, firstCount)
            val (secondBase, secondLen) =
              clamp ("sendv.b", secondData, secondLength, secondOffset, secondCount)
            val iov = B.alloca (cx, "sendv.iov", "[4 x i64]")
            fun slot (index, value) =
              B.store (cx, "i64", value,
                       B.getelementptr (cx, "sendv.slot", "[4 x i64]", iov,
                                        [ ("i32", "0")
                                        , ("i32", Int.toString index)
                                        ]))
            val () =
              slot (0, B.ptrtoint (cx, "sendv.a.base", "ptr", firstBase,
                                   "i64"))
            val () = slot (1, firstLen)
            val () =
              slot (2, B.ptrtoint (cx, "sendv.b.base", "ptr", secondBase,
                                   "i64"))
            val () = slot (3, secondLen)
            val sent =
              B.call (cx, "sendv.sent", "i64", "writev",
                      "i32 " ^ #text fd ^ ", ptr " ^ iov ^ ", i32 2")
          in
            result sent
          end
      | ("sys.scratch_enter", []) =>
          ( if Memory.arenaEnabled () then
              if stackMode then arenaMark ()
              else B.callVoid (cx, "yack_scratch_enter", "")
            else ()
          ; { text = "", ty = resultTy, const = true }
          )
      | ("sys.scratch_enter_all", []) =>
          ( if Memory.arenaEnabled () then
              if stackMode then arenaMark ()
              else B.callVoid (cx, "yack_scratch_enter_all", "")
            else ()
          ; { text = "", ty = resultTy, const = true }
          )
      | ("sys.scratch_leave", []) =>
          ( if Memory.arenaEnabled () then
              if stackMode then arenaRelease ()
              else B.callVoid (cx, "yack_scratch_leave", "")
            else ()
          ; { text = "", ty = resultTy, const = true }
          )
      | ("sys.thread_spawn", [worker, argument]) =>
          let
            val reg =
              B.call (cx, "thread.id", "i64", "yack_thread_spawn",
                      "ptr " ^ #text worker ^ ", i64 " ^ #text argument)
          in
              { text = reg, ty = resultTy, const = false }
          end
      | ("sys.thread_spawn_closure", [body]) =>
          let

            val bodyResult =
              case #ty body of
                Ir.TClosure (_, _, result) => result
              | Ir.TFun (_, result) => result
              | other =>
                  raise Fail
                    ("internal: sys.thread_spawn_closure: body is not a closure (`" ^
                     Ir.tyToString other ^ "`")
          in
            if isUnit bodyResult then
              let
                val reg =
                  B.call (cx, "thread.closure", "i64",
                          "yack_thread_spawn_closure", "ptr " ^ #text body)
              in
                { text = reg, ty = resultTy, const = false }
              end
            else
              let
                val entry = threadValueEntry (cx, bodyResult)
                val reg =
                  B.call (cx, "thread.closure", "i64",
                          "yack_thread_spawn_closure_with",
                          "ptr " ^ #text body ^ ", ptr @" ^ entry)
              in
                { text = reg, ty = resultTy, const = false }
              end
          end
      | ("sys.thread_join", [thread]) =>
          ( B.callVoid (cx, "yack_thread_join", "i64 " ^ #text thread)
          ; { text = "", ty = resultTy, const = true }
          )
      | ("sys.thread_join_value", [thread]) =>

          if isUnit resultTy then
            ( B.callVoid (cx, "yack_thread_join", "i64 " ^ #text thread)
            ; { text = "", ty = resultTy, const = true }
            )
          else
            let
              val slot =
                B.call (cx, "thread.join.slot", "ptr",
                        "yack_thread_join_value", "i64 " ^ #text thread)
              val value = B.load (cx, "thread.join.value", llvmTy resultTy, slot)
              val _ = B.callVoid (cx, "free", "ptr " ^ slot)
            in
              { text = value, ty = resultTy, const = false }
            end

      | ("sys.chan_create", [capacity, wake]) =>
          result
            (B.call (cx, "chan.create", "i64", "yack_chan_create",
                     "i64 " ^ #text capacity ^ ", i64 " ^ #text wake))
      | ("sys.chan_send_node", [h, value]) =>
          let
            val payloadTy = llvmTy (#ty value)
            val oomLabel = freshLabel "chan.send.oom"
            val okLabel = freshLabel "chan.send.ok"
            val size = B.storageSize (cx, "chan.send.size",
                                      B.chanNodeTy payloadTy)
            val node =
              B.mallocOrAbort (cx, "chan.send.node", size, oomLabel, okLabel)
            val _ = B.label (cx, oomLabel)
            val _ = B.callVoid (cx, "yack_abort_msg", "ptr @.yack_msg_oom")
            val _ = B.unreachable (cx)
            val _ = B.label (cx, okLabel)

            val _ = B.store (cx, "ptr", "null", node)
            val payloadPtr =
              B.chanPayloadPtr (cx, "chan.send.payload", payloadTy, node)
            val _ = B.store (cx, payloadTy, #text value, payloadPtr)
            val enqueued =
              B.call (cx, "chan.send.result", "i64", "yack_chan_push",
                      "i64 " ^ #text h ^ ", ptr " ^ node)
          in
            { text = enqueued, ty = resultTy, const = false }
          end
      | ("sys.chan_take", [nodeHandle]) =>

          let
            val payloadTy = llvmTy resultTy
            val node =
              B.inttoptr (cx, "chan.take.node", "i64", #text nodeHandle, "ptr")
            val payloadPtr =
              B.chanPayloadPtr (cx, "chan.take.payload", payloadTy, node)
            val value = B.load (cx, "chan.take.value", payloadTy, payloadPtr)
            val _ = B.callVoid (cx, "free", "ptr " ^ node)
          in
            { text = value, ty = resultTy, const = false }
          end
      | ("sys.chan_recv_node", [h]) =>
          result
            (B.call (cx, "chan.recv.node", "i64", "yack_chan_recv_node",
                     "i64 " ^ #text h))
      | ("sys.chan_try_recv_node", [h]) =>
          result
            (B.call (cx, "chan.try.recv.node", "i64",
                     "yack_chan_try_recv_node", "i64 " ^ #text h))
      | ("sys.chan_clone_sender", [h]) =>
          ( B.callVoid (cx, "yack_chan_clone_sender", "i64 " ^ #text h)
          ; { text = "", ty = resultTy, const = true }
          )
      | ("sys.chan_close_sender", [h]) =>
          ( B.callVoid (cx, "yack_chan_close_sender", "i64 " ^ #text h)
          ; { text = "", ty = resultTy, const = true }
          )
      | ("sys.chan_shutdown_receiver", [h]) =>
          ( B.callVoid (cx, "yack_chan_shutdown_receiver", "i64 " ^ #text h)
          ; { text = "", ty = resultTy, const = true }
          )
      | ("sys.chan_release", [h]) =>
          ( B.callVoid (cx, "yack_chan_release", "i64 " ^ #text h)
          ; { text = "", ty = resultTy, const = true }
          )
      | ("sys.trace_enter", [site, _]) =>
          (

            B.raw (cx, "; yack.alloc site=" ^ #text site)
          ; B.callVoid (cx, "yack_trace_enter", "i64 " ^ #text site)
          ; { text = "", ty = resultTy, const = true }
          )
      | ("sys.trace_leave", []) =>
          ( B.callVoid (cx, "yack_trace_leave", "")
          ; { text = "", ty = resultTy, const = true }
          )
      | ("sys.errno", []) =>
          let
            val errnoPtr =
              B.call (cx, "sys.errnop", "ptr", "__errno_location", "")
            val reg = B.load (cx, "sys.errno", "i32", errnoPtr)
          in
            result reg
          end
      | ("sys.install_stop_signals", []) =>
          ( B.callVoid (cx, "yack_install_stop_signals", "")
          ; { text = "", ty = resultTy, const = true }
          )
      | ("sys.stop_requested", []) =>
          let
            val raw =
              B.call (cx, "sys.stop", "i32", "yack_stop_requested", "")
            val flag = B.icmp (cx, "sys.stop.bool", "ne", "i32", raw, "0")
          in
            result flag
          end
      | ("sys.sleep_ms", [milliseconds]) =>
          let
            val width =
              B.sext (cx, "sys.sleep.ms", "i32", #text milliseconds, "i64")
            val () = B.callVoid (cx, "yack_sleep_ms", "i64 " ^ width)
          in
            { text = "", ty = resultTy, const = true }
          end
      | ("sys.mem_budget_set", [bytes]) =>
          let
            val () =
              B.callVoid (cx, "yack_mem_budget_set", "i64 " ^ #text bytes)
          in
            { text = "", ty = resultTy, const = true }
          end
      | ("sys.mem_budget_get", []) =>
          result (B.call (cx, "budget.get", "i64", "yack_mem_budget_get", ""))
      | ("sys.mem_budget_take", [bytes]) =>
          result
            (B.call (cx, "budget.take", "i1", "yack_mem_budget_take",
                     "i64 " ^ #text bytes))
      | ("sys.mem_budget_failed", []) =>
          result
            (B.call (cx, "budget.failed", "i1", "yack_mem_budget_failed", ""))
      | ("sys.monotonic_ms", []) =>
          let val reg = B.call (cx, "sys.monotonic", "i64",
                                "yack_monotonic_ms", "")
          in
            result reg
          end
      | ("sys.realtime_ms", []) =>
          let val reg = B.call (cx, "sys.realtime", "i64",
                                "yack_realtime_ms", "")
          in
            result reg
          end
      | _ =>
          { text = "0", ty = resultTy, const = true }
    end

  and lowerExtern (cx : LlvmCtx.t) (name, lowered, resultTy) =
    let
      val allocString = LlvmLocal.allocStringForSite cx (Ir.Base Ir.Current)
      fun stringData value =
        Str.data (cx, #text value)
      fun cString value =
        let
          val data = stringData value
          val length = Str.length (cx, #text value)
          val size = B.add (cx, "extern.size", "i64", length, "1")
          val memory = allocString size
          val () =
            B.callVoid (cx, "memcpy",
                        "ptr " ^ memory ^ ", ptr " ^ data ^ ", i64 " ^ length)
          val endPointer =
            B.getelementptr (cx, "extern.end", "i8", memory,
                             [ ("i64", length) ])
          val () = B.store (cx, "i8", "0", endPointer)
        in
          memory
        end
      fun arrayData value =
        let
          val field =
            B.getelementptr (cx, "extern.field", "{ ptr, i64, i64, ptr }",
                             #text value,
                             [ ("i32", "0"), ("i32", "0") ])
          val data = B.load (cx, "extern.array", "ptr", field)
        in
          data
        end
      val temporaries = ref []
      fun argumentText value =
        case #ty value of
          Ir.Int _ => abiArgument (#ty value) (#text value)
        | Ir.Float _ => llvmTy (#ty value) ^ " " ^ #text value
        | Ir.TCPtr => "ptr " ^ #text value
        | Ir.TExternPtr _ => "ptr " ^ #text value
        | Ir.TString =>
            let val memory = cString value in
              temporaries := memory :: !temporaries;
              "ptr " ^ memory
            end
        | Ir.TBorrow (Ir.TString, _) =>
            let val memory = cString value in
              temporaries := memory :: !temporaries;
              "ptr " ^ memory
            end
        | Ir.TArray _ => "ptr " ^ arrayData value
        | Ir.TBorrow (Ir.TArray _, _) => "ptr " ^ arrayData value
        | _ => "i64 0"
      val symbol = String.extract (name, String.size "extern:", NONE)
      val argumentTexts = List.map argumentText lowered
      val arguments = String.concatWith ", " argumentTexts
      val resultText = if isUnit resultTy then "void" else abiResultTy resultTy
      fun freeTemporaries () =
        List.app
          (fn memory => B.callVoid (cx, "yack_free", "ptr " ^ memory))
          (!temporaries)
    in
      if isUnit resultTy then
        ( B.callVoid (cx, symbol, arguments)
        ; freeTemporaries ()
        ; { text = "", ty = resultTy, const = true }
        )
      else
        let val reg = B.call (cx, "extern.result", resultText, symbol, arguments)
        in
          ( freeTemporaries ()
          ; { text = reg, ty = resultTy, const = false } )
        end
    end

  and lowerExternView (cx : LlvmCtx.t) (lowered, resultTy) =
    let
      val freshLabel = LlvmEmit.freshLabel cx
      val size =
        case resultTy of
          Ir.TBorrow (Ir.TRecord (_, Ir.DExtern (_, size)), _) => size
        | _ => 0
      val value =
        case lowered of
          argument :: _ => argument
        | [] => { text = "null", ty = Ir.TArray (Ir.Int 8), const = true }
      val badLabel = freshLabel "extern.view.bad"
      val goodLabel = freshLabel "extern.view.good"
      val field =
        B.getelementptr (cx, "extern.view.field", "{ ptr, i64, i64, ptr }",
                         #text value, [ ("i32", "0"), ("i32", "0") ])
      val data = B.load (cx, "extern.view.data", "ptr", field)
      val lengthPointer =
        B.getelementptr (cx, "extern.view.lenp", "{ ptr, i64, i64, ptr }",
                         #text value, [ ("i32", "0"), ("i32", "1") ])
      val length = B.load (cx, "extern.view.length", "i64", lengthPointer)
      val ok =
        B.icmp (cx, "extern.view.ok", "uge", "i64", length,
                Int.toString size)
      val () = B.condBr (cx, ok, goodLabel, badLabel)
      val () = B.label (cx, badLabel)
      val () =
        B.callVoid (cx, "yack_abort_bounds",
                    "i64 " ^ Int.toString size ^ ", i64 " ^ length)
      val () = B.unreachable cx
      val () = B.label (cx, goodLabel)
    in
      { text = data, ty = resultTy, const = false }
    end

  and lowerExternViewPtr (cx : LlvmCtx.t) (lowered, resultTy) =
    let
      val freshLabel = LlvmEmit.freshLabel cx
      val size =
        case resultTy of
          Ir.TBorrow (Ir.TRecord (_, Ir.DExtern (_, size)), _) => size
        | _ => 0
      val address =
        case lowered of
          argument :: _ => argument
        | [] => { text = "null", ty = Ir.TCPtr, const = true }
      val requested =
        case lowered of
          _ :: argument :: _ => argument
        | _ => { text = "0", ty = Ir.Int 32, const = true }
      val badLabel = freshLabel "extern.view.ptr.bad"
      val goodLabel = freshLabel "extern.view.ptr.good"
      val requested64 =
        B.sext (cx, "extern.view.ptr.size64", "i32", #text requested, "i64")
      val matches =
        B.icmp (cx, "extern.view.ptr.matches", "eq", "i64", requested64,
                Int.toString size)
      val nonNull =
        B.icmp (cx, "extern.view.ptr.nonnull", "ne", "ptr", #text address,
                "null")
      val valid =
        B.andb (cx, "extern.view.ptr.valid", "i1", matches, nonNull)
      val () = B.condBr (cx, valid, goodLabel, badLabel)
      val () = B.label (cx, badLabel)
      val () = B.callVoid (cx, "abort", "")
      val () = B.unreachable cx
      val () = B.label (cx, goodLabel)
    in
      { text = #text address, ty = resultTy, const = false }
    end

end
