structure LlvmMatch =
struct
  open LlvmTypes
  structure B = LlvmBuild

  fun dropValue (cx : LlvmCtx.t) (value, ty) =
    LlvmDrop.dropValue cx (value, ty)

  fun dropValueSkipping (cx : LlvmCtx.t) (value, ty, skip) =
    LlvmDrop.dropValueSkipping cx (value, ty, skip)

  fun freeIfHeap (cx : LlvmCtx.t) value =
    LlvmDrop.freeIfHeap cx value

  fun emitCleanup (cx : LlvmCtx.t) (cleanup : cleanup list) =
    List.app
      (fn CleanupDrop value => dropValue cx (value, #ty value)
        | CleanupFree value => freeIfHeap cx value)
      cleanup

  fun isSomeBorrowedAggregate (value : value) =
    case LlvmValue.borrowedAggregateTy (#ty value) of
      SOME _ => true
    | NONE => false

  and testPattern (cx : LlvmCtx.t)
    (owned, borrowed, value : value, pattern, success, failure, locals) =
    case pattern of
      Ir.PWildcard =>
        let
          val _ = B.br (cx, success)
          val cleanup =
            if not borrowed andalso LlvmDrop.needsDrop (#ty value) then
              [CleanupDrop value]
            else []
        in
          (locals, cleanup, [])
        end
    | Ir.PVar (name, patternTy) =>
        let
          val copied =
            not borrowed andalso
            not owned andalso
            (case #ty value of
               Ir.TData (_, _, true) => true
             | _ => false)

          val spilled =
            InlineData.isInlineTy (#ty value) andalso
            (borrowed orelse
             (case patternTy of Ir.TBorrow _ => true | _ => false))
          val bound =
            if spilled then
              let
                val slot = LlvmLocal.allocStack cx (#ty value)
                val _ =
                  B.store (cx, llvmTy (#ty value), #text value, slot)
              in
                { text = slot, ty = Ir.TBorrow (#ty value, false)
                , const = false }
              end
            else if copied then LlvmValue.copyValue cx (value, #ty value) else value
          val locals' = LlvmLocal.bindLocal cx locals name bound
          val guardCleanup =
            if copied then [CleanupDrop bound] else []
        in
          B.br (cx, success);
          (locals', [], guardCleanup)
        end
    | Ir.PBool expected =>
        let
          val reg =
            B.icmp (cx, "pat", "eq", "i1", #text value,
                    if expected then "true" else "false")
        in
          B.condBr (cx, reg, success, failure);
          (locals, [], [])
        end
    | Ir.PInt (expected, _) =>
        let
          val reg =
            B.icmp (cx, "pat", "eq", llvmTy (#ty value), #text value,
                    LlvmEmit.intText expected)
        in
          B.condBr (cx, reg, success, failure);
          (locals, [], [])
        end
    | Ir.PString (literal, rest, _) =>
        let
          val name = LlvmEmit.registerString cx literal
          val literalLength = String.size literal
          val data = Str.data (cx, #text value)
          val length = Str.length (cx, #text value)
          val longEnough =
            B.icmp (cx, "str.pat.lenok",
                    (case rest of NONE => "eq" | SOME _ => "uge"),
                    "i64", length, Int.toString literalLength)
          val matched =
            if literalLength = 0 then
              B.andb (cx, "str.pat.ok", "i1", longEnough, "true")
            else
              let
                val comparison =
                  B.call (cx, "str.pat.cmp", "i32", "memcmp",
                          "ptr " ^ data ^ ", ptr @" ^ name ^ ", i64 " ^
                          Int.toString literalLength)
                val equal =
                  B.icmp (cx, "str.pat.eq", "eq", "i32", comparison, "0")
              in
                B.andb (cx, "str.pat.ok", "i1", longEnough, equal)
              end
          val matchedLabel = LlvmEmit.freshLabel cx "pat.string"
          val _ = B.condBr (cx, matched, matchedLabel, failure)
          val _ = B.label (cx, matchedLabel)
        in
          case rest of
            NONE =>
              ( B.br (cx, success)
              ; ( locals
                , if borrowed then [] else [CleanupDrop value]
                , []
                )
              )
          | SOME subpattern =>
              let
                val suffix =
                  copyStringSuffix cx (value, data, length, literalLength)
                val subFailure = LlvmEmit.freshLabel cx "pat.string.subfail"
                val (locals', cleanup, guardCleanup) =
                  testPattern cx
                    (owned, borrowed, suffix, subpattern, success,
                     subFailure, locals)
                val _ = B.label (cx, subFailure)
                val _ = emitCleanup cx [CleanupDrop suffix]
                val _ = B.br (cx, failure)
              in
                ( locals'
                , cleanup @
                  (if borrowed then [] else [CleanupDrop value])
                , CleanupDrop suffix :: guardCleanup
                )
              end
        end
    | Ir.PBytes (bytes, rest, _) =>
        let
          val name = LlvmEmit.registerString cx bytes
          val literalLength = String.size bytes
          val headerTy = "{ ptr, i64, i64, ptr }"
          val dataPtr =
            B.getelementptr (cx, "bytes.pat.datap", headerTy, #text value,
                             [("i32", "0"), ("i32", "0")])
          val data = B.load (cx, "bytes.pat.data", "ptr", dataPtr)
          val lengthPtr =
            B.getelementptr (cx, "bytes.pat.lenp", headerTy, #text value,
                             [("i32", "0"), ("i32", "1")])
          val length = B.load (cx, "bytes.pat.len", "i64", lengthPtr)
          val longEnough =
            B.icmp (cx, "bytes.pat.lenok",
                    (case rest of NONE => "eq" | SOME _ => "uge"),
                    "i64", length, Int.toString literalLength)
          val matched =
            if literalLength = 0 then
              B.andb (cx, "bytes.pat.ok", "i1", longEnough, "true")
            else
              let
                val comparison =
                  B.call (cx, "bytes.pat.cmp", "i32", "memcmp",
                          "ptr " ^ data ^ ", ptr @" ^ name ^ ", i64 " ^
                          Int.toString literalLength)
                val equal =
                  B.icmp (cx, "bytes.pat.eq", "eq", "i32", comparison, "0")
              in
                B.andb (cx, "bytes.pat.ok", "i1", longEnough, equal)
              end
          val matchedLabel = LlvmEmit.freshLabel cx "pat.bytes"
          val _ = B.condBr (cx, matched, matchedLabel, failure)
          val _ = B.label (cx, matchedLabel)
        in
          case rest of
            NONE =>
              ( B.br (cx, success)
              ; ( locals
                , if borrowed then [] else [CleanupDrop value]
                , []
                )
              )
          | SOME subpattern =>
              let
                val suffix =
                  copyBytesSuffix cx (value, data, length, literalLength)
                val subFailure = LlvmEmit.freshLabel cx "pat.bytes.subfail"
                val (locals', cleanup, guardCleanup) =
                  testPattern cx
                    (owned, borrowed, suffix, subpattern, success,
                     subFailure, locals)
                val _ = B.label (cx, subFailure)
                val _ = emitCleanup cx [CleanupDrop suffix]
                val _ = B.br (cx, failure)
              in
                ( locals'
                , cleanup @
                  (if borrowed then [] else [CleanupDrop value])
                , CleanupDrop suffix :: guardCleanup
                )
              end
        end
    | Ir.PTuple (patterns, ty) =>
        let

          val borrowedHere = borrowed orelse isSomeBorrowedAggregate value
          val value = LlvmValue.derefBorrowedAggregate cx value
          val types =
            case ty of Ir.TTuple types => types | _ => []
          fun extract (index, ty) =
            let
              val reg =
                B.extractvalue (cx, "field", llvmTy (#ty value), #text value,
                                index)
            in

              { text = reg
              , ty = (case ty of
                        Ir.TBorrow (inner, _) =>
                          if InlineData.isInlineTy inner then inner else ty
                      | _ => ty)
              , const = false }
            end
          fun loop (index, patterns, types, acc) =
            case (patterns, types) of
              (pattern :: restPatterns, ty :: restTypes) =>
                loop (index + 1, restPatterns, restTypes,
                      (extract (index, ty), pattern) :: acc)
              | _ => List.rev acc
          val pairs = loop (0, patterns, types, [])
        in
          testSequence cx (owned, borrowedHere, pairs, success, failure, locals)
        end
    | Ir.PRecord (patterns, ty) =>
        let

          val borrowedHere = borrowed orelse isSomeBorrowedAggregate value
          val value = LlvmValue.derefBorrowedAggregate cx value
          val fields =
            case ty of Ir.TRecord (fields, _) => fields | _ => []
          fun extract (index, ty) =
            let
              val reg =
                B.extractvalue (cx, "field", llvmTy (#ty value), #text value,
                                index)
            in

              { text = reg
              , ty = (case ty of
                        Ir.TBorrow (inner, _) =>
                          if InlineData.isInlineTy inner then inner else ty
                      | _ => ty)
              , const = false }
            end
          fun loop (index, fields, patterns, acc) =
            case (fields, patterns) of
              ((_, ty) :: restFields, (_, pattern) :: restPatterns) =>
                loop (index + 1, restFields, restPatterns,
                      (extract (index, ty), pattern) :: acc)
              | _ => List.rev acc
          val pairs = loop (0, fields, patterns, [])
        in
          testSequence cx (owned, borrowedHere, pairs, success, failure, locals)
        end
    | Ir.PCtor (dataName, constructor, argument, _) =>
        (case LlvmValue.findData cx dataName of
           NONE =>
             (B.br (cx, failure); (locals, [], []))
         | SOME definition =>
             (case LlvmValue.constructorInfo cx definition constructor of
                NONE =>
                  (B.br (cx, failure); (locals, [], []))
              | SOME (tag, payloadField, argumentType) =>
                  let
                    val structTy = "%" ^ dataName
                    val tagPtr =
                      B.getelementptrInbounds
                        (cx, "tagp", structTy,
                         LlvmValue.cellPointer cx (dataName, value),
                         [("i32", "0"), ("i32", "0")])
                    val tagValue = B.load (cx, "tag", "i32", tagPtr)
                    val compare =
                      B.icmp (cx, "istag", "eq", "i32", tagValue,
                              Int.toString tag)
                    val tagOk = LlvmEmit.freshLabel cx "pat.tag"
                    val _ = B.condBr (cx, compare, tagOk, failure)
                    val _ = B.label (cx, tagOk)
                  in
                    case (argument, argumentType) of
                      (SOME subpattern, SOME elementTy) =>
                        let
                          val payloadPtr =
                            B.getelementptrInbounds
                              (cx, "payload", structTy,
                               LlvmValue.cellPointer cx (dataName, value),
                               [("i32", "0"),
                                ("i32", Int.toString payloadField)])
                          val payload =
                            B.load (cx, "payloadv", storageTy elementTy,
                                    payloadPtr)
                          val (locals', cleanup, guardCleanup) =
                            testPattern cx
                              ( owned
                              , borrowed
                              , { text = payload, ty = elementTy
                                , const = false }
                              , subpattern, success, failure, locals
                              )
                        in
                          ( locals'
                          , cleanup @
                            (if borrowed orelse InlineData.isInline dataName then []
                             else [CleanupFree value])
                          , guardCleanup
                          )
                        end
                    | _ =>
                        ( B.br (cx, success)
                        ; ( locals
                          , if borrowed orelse InlineData.isInline dataName then []
                            else [CleanupFree value]
                          , []
                          )
                        )
                  end))

  and testSequence (cx : LlvmCtx.t)
    (owned, borrowed, pairs, success, failure, locals) =
    let
      fun loop (remaining, locals, cleanup, guardCleanup) =
        case remaining of
          [] =>
            ( B.br (cx, success)
            ; (locals, cleanup, guardCleanup)
            )
        | (value, pattern) :: rest =>
            let
              val next = LlvmEmit.freshLabel cx "pat.next"
              val pairFailure =
                if List.null guardCleanup then failure
                else LlvmEmit.freshLabel cx "pat.fail"
              val (locals', cleanup', guardCleanup') =
                testPattern cx
                  (owned, borrowed, value, pattern, next, pairFailure,
                   locals)
              val _ =
                if pairFailure = failure then ()
                else
                  ( B.label (cx, pairFailure)
                  ; emitCleanup cx guardCleanup
                  ; B.br (cx, failure)
                  )
              val _ = B.label (cx, next)
            in
              loop
                ( rest
                , locals'
                , cleanup @ cleanup'
                , guardCleanup @ guardCleanup'
                )
            end
    in
      loop (pairs, locals, [], [])
    end

  and copyStringSuffix (cx : LlvmCtx.t) (value : value, data, length, start) =
    let
      val owned = Str.owned (cx, #text value)
      val start64 = Int64.fromInt start
      val suffixLength =
        B.sub (cx, "str.pat.suffixlen", "i64", length,
               Int64.toString start64)
      val viewPointer =
        B.getelementptr (cx, "str.pat.viewptr", "i8", data,
                         [("i64", Int64.toString start64)])
      val copyLabel = LlvmEmit.freshLabel cx "pat.string.copy"
      val viewLabel = LlvmEmit.freshLabel cx "pat.string.view"
      val doneLabel = LlvmEmit.freshLabel cx "pat.string.done"
      val _ = B.condBr (cx, owned, copyLabel, viewLabel)
      val _ = B.label (cx, copyLabel)
      val size =
        B.add (cx, "str.pat.size", "i64", suffixLength, "1")
      val memory =
        B.call (cx, "str.pat.mem", "ptr", "yack_string_alloc",
                "i64 " ^ size)
      val _ =
        B.callDiscard (cx, "ptr", "memcpy",
                       "ptr " ^ memory ^ ", ptr " ^ viewPointer ^
                       ", i64 " ^ suffixLength)
      val endPointer =
        B.getelementptr (cx, "str.pat.end", "i8", memory,
                         [("i64", suffixLength)])
      val _ = B.store (cx, "i8", "0", endPointer)
      val copy2 = Str.make (cx, memory, suffixLength, "true")
      val _ = B.br (cx, doneLabel)
      val _ = B.label (cx, viewLabel)
      val view2 = Str.make (cx, viewPointer, suffixLength, "false")
      val _ = B.br (cx, doneLabel)
      val _ = B.label (cx, doneLabel)
      val result =
        B.phi (cx, "str.pat.suffix", stringTy,
               [(copy2, copyLabel), (view2, viewLabel)])
    in
      { text = result, ty = Ir.TString, const = false }
    end

  and copyBytesSuffix (cx : LlvmCtx.t)
    (value : value, sourceData, length, start) =
    let
      val start64 = Int64.fromInt start
      val headerTy = "{ ptr, i64, i64, ptr }"
      val suffixLength =
        B.sub (cx, "bytes.pat.suffixlen", "i64", length,
               Int64.toString start64)
      val small =
        B.icmp (cx, "bytes.pat.small", "slt", "i64", suffixLength, "4")
      val capacity =
        B.select (cx, "bytes.pat.capacity", small, "i64", "4", suffixLength)

      val region = !(#currentRegionArg cx)
      val stackMode = #stackMode cx
      val useRegion =
        stackMode andalso not (List.null (!(#arenaMarks cx)))
      val allocBytes =
        fn size =>
          if useRegion then
            ( LlvmLocal.ensureRegionFor cx region
            ; B.call (cx, "bytes.pat.alloc", "ptr", "yack_region_alloc",
                      "ptr " ^ region ^ ", i64 " ^ size)
            )
          else
            B.call (cx, "bytes.pat.alloc", "ptr", "yack_root_alloc",
                    "i64 " ^ size)
      val data = allocBytes capacity
      val source =
        B.getelementptr (cx, "bytes.pat.source", "i8", sourceData,
                         [("i64", Int64.toString start64)])
      val empty =
        B.icmp (cx, "bytes.pat.empty", "eq", "i64", suffixLength, "0")
      val copyLabel = LlvmEmit.freshLabel cx "bytes.pat.copy"
      val copiedLabel = LlvmEmit.freshLabel cx "bytes.pat.copied"
      val _ = B.condBr (cx, empty, copiedLabel, copyLabel)
      val _ = B.label (cx, copyLabel)
      val _ =
        B.callDiscard (cx, "ptr", "memcpy",
                       "ptr " ^ data ^ ", ptr " ^ source ^
                       ", i64 " ^ suffixLength)
      val _ = B.br (cx, copiedLabel)
      val _ = B.label (cx, copiedLabel)
      val header = allocBytes "32"
      val dataPtr =
        B.getelementptr (cx, "bytes.pat.newdatap", headerTy, header,
                         [("i32", "0"), ("i32", "0")])
      val _ = B.store (cx, "ptr", data, dataPtr)
      val lengthPtr =
        B.getelementptr (cx, "bytes.pat.newlenp", headerTy, header,
                         [("i32", "0"), ("i32", "1")])
      val _ = B.store (cx, "i64", suffixLength, lengthPtr)
      val capacityPtr =
        B.getelementptr (cx, "bytes.pat.newcapp", headerTy, header,
                         [("i32", "0"), ("i32", "2")])
      val _ = B.store (cx, "i64", capacity, capacityPtr)
      val ownerPtr =
        B.getelementptr (cx, "bytes.pat.ownerp", headerTy, header,
                         [("i32", "0"), ("i32", "3")])
      val _ =
        B.store (cx, "ptr", (if useRegion then region else "null"), ownerPtr)
    in
      { text = header, ty = Ir.TArray (Ir.Int 8), const = false }
    end

  and lowerMatch (cx : LlvmCtx.t)
    (locals : localEntry list, scrutinee : Ir.expr, branches, resultTy : Ir.ty) =
    let
      val scrutineeValue = LlvmCtx.lowerExpr cx locals scrutinee
      val scrutineeBorrowed =
        case #ty scrutineeValue of
          Ir.TBorrow _ => true
        | _ => false
      val scrutineeOwned =
        if scrutineeBorrowed then false
        else
          case scrutinee of
            Ir.Copy _ => true
          | Ir.Ctor _ => true
          | _ => false
      val join = LlvmEmit.freshLabel cx "match.end"
      val resultSlot =
        if isUnit resultTy then NONE else SOME (LlvmLocal.allocStack cx resultTy)
      fun emitDrops (locals, drops) =
        List.app
          (fn ({name, ty, skip, ...} : Ir.drop) =>
            case LlvmLocal.findLocal cx locals name of
              SOME value => dropValueSkipping cx (value, ty, skip)
            | NONE => ())
          drops
      fun lowerBranch ((pattern, guard, body, drops), remaining) =
        let
          val bodyLabel = LlvmEmit.freshLabel cx "match.body"
          val failure = LlvmEmit.freshLabel cx "match.fail"
          val (locals', cleanup, guardCleanup) =
            testPattern cx
              ( scrutineeOwned, scrutineeBorrowed, scrutineeValue,
                pattern, bodyLabel, failure, locals )
          val _ = B.label (cx, bodyLabel)

          val (cleanup, body, restoreTokens) =
            case body of
              Ir.Reset (key, inner) =>
                let
                  val saved = !(#reuseTokens cx)
                  val _ = (#reuseTokens cx) := (key, scrutineeValue) :: saved
                  val cleanup' =
                    List.filter
                      (fn CleanupFree value =>
                          #text value <> #text scrutineeValue
                        | _ => true)
                      cleanup
                in
                  (cleanup', inner, fn () => (#reuseTokens cx) := saved)
                end
            | _ => (cleanup, body, fn () => ())
          val _ =
            case guard of
              NONE => emitCleanup cx cleanup
            | SOME condition =>
                let
                  val guardPass = LlvmEmit.freshLabel cx "match.guardpass"
                  val guardFail = LlvmEmit.freshLabel cx "match.guardfail"
                  val conditionValue =
                    LlvmValue.coerce cx (LlvmCtx.lowerExpr cx locals' condition, Ir.Bool)
                  val _ =
                    B.condBr (cx, #text conditionValue, guardPass, guardFail)

                  val _ = B.label (cx, guardFail)
                  val _ = emitCleanup cx guardCleanup
                  val _ = B.br (cx, failure)
                  val _ = B.label (cx, guardPass)
                  val _ = emitCleanup cx cleanup
                in
                  ()
                end
          val bodyValue = LlvmCtx.lowerExpr cx locals' body
          val _ = restoreTokens ()
          val _ = emitDrops (locals', drops)
          val _ =
            case resultSlot of
              SOME slot =>
                B.store (cx, llvmTy resultTy,
                         #text (LlvmValue.coerce cx (bodyValue, resultTy)),
                         slot)
            | NONE => ()
          val _ = B.br (cx, join)
        in
          case remaining of
            [] =>
              (B.label (cx, failure); B.unreachable (cx))
          | next :: rest =>
              (B.label (cx, failure); lowerBranch (next, rest))
        end
    in
      case branches of
        [] => { text = "", ty = Ir.Unit, const = true }
      | first :: rest =>
          let
            val _ = lowerBranch (first, rest)
            val _ = B.label (cx, join)
          in
            case resultSlot of
              NONE => { text = "", ty = Ir.Unit, const = true }
            | SOME slot =>
                let
                  val reg = B.load (cx, "load", llvmTy resultTy, slot)
                in
                  { text = reg, ty = resultTy, const = false }
                end
          end
    end

  fun placeSteps (cx : LlvmCtx.t) (Ir.Var (name, _, _)) = SOME (name, [])
    | placeSteps (cx : LlvmCtx.t) (Ir.Field (base, index, _)) =
        (case placeSteps cx base of
           SOME (name, steps) => SOME (name, steps @ [index])
         | NONE => NONE)
    | placeSteps (cx : LlvmCtx.t) (Ir.TupleIndex (base, index, _)) =
        (case placeSteps cx base of
           SOME (name, steps) => SOME (name, steps @ [index])
         | NONE => NONE)
    | placeSteps (_ : LlvmCtx.t) _ = NONE
end
