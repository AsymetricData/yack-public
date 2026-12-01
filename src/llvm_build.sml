structure LlvmBuild =
struct

  fun raw (cx : LlvmCtx.t, line : string) = LlvmEmit.emit cx line

  fun withReg (cx : LlvmCtx.t, prefix : string, text : string) =
    let
      val register = LlvmEmit.fresh cx prefix
    in
      LlvmEmit.emitLine cx (register ^ " = " ^ text);
      register
    end

  fun noteSymbol (cx : LlvmCtx.t, symbol : string) =
    (#calledSymbols cx) := symbol :: !(#calledSymbols cx)

  fun isSymbolChar ch =
    Char.isAlphaNum ch orelse ch = #"." orelse ch = #"_" orelse
    ch = #"$" orelse ch = #"-"

  fun leadingSymbol piece =
    let
      val size = String.size piece
      fun loop index =
        if index < size andalso isSymbolChar (String.sub (piece, index)) then
          loop (index + 1)
        else
          index
    in
      String.substring (piece, 0, loop 0)
    end

  fun noteCall (cx : LlvmCtx.t, callee : string, arguments : string) =
    ( (if callee = "" then () else noteSymbol (cx, callee))
    ; List.app
        (fn piece =>
           let val symbol = leadingSymbol piece in
             if symbol = "" then () else noteSymbol (cx, symbol)
           end)
        (String.fields (fn ch => ch = #"@") arguments)
    )

  fun constantGlobal (name : string, ty : string, initializer : string) =
    "@" ^ name ^ " = private constant " ^ ty ^ " " ^ initializer

  fun label (cx : LlvmCtx.t, name : string) =
    ( (#inEntryBlock cx) := (name = "entry")
    ; LlvmEmit.emitLine cx (name ^ ":")
    )

  fun br (cx : LlvmCtx.t, target : string) =
    ( (#inEntryBlock cx) := false
    ; LlvmEmit.emitLine cx ("br label %" ^ target)
    )

  fun condBr (cx : LlvmCtx.t, condition : string, thenLabel : string,
              elseLabel : string) =
    ( (#inEntryBlock cx) := false
    ; LlvmEmit.emitLine cx
        ("br i1 " ^ condition ^ ", label %" ^ thenLabel ^
         ", label %" ^ elseLabel)
    )

  fun condBrWeights (cx : LlvmCtx.t, condition : string, thenLabel : string,
                     elseLabel : string, thenWeight : int,
                     elseWeight : int) =
    ( (#inEntryBlock cx) := false
    ; LlvmEmit.emitLine cx
        ("br i1 " ^ condition ^ ", label %" ^ thenLabel ^
         ", label %" ^ elseLabel ^
         ", !prof !{!\"branch_weights\", i32 " ^ Int.toString thenWeight ^
         ", i32 " ^ Int.toString elseWeight ^ "}")
    )

  fun switch (cx : LlvmCtx.t, ty : string, value : string,
              defaultLabel : string, cases : (string * string) list) =
    let
      val casesText =
        String.concatWith " "
          (List.map
             (fn (caseValue, caseLabel) =>
                caseValue ^ ", label %" ^ caseLabel)
             cases)
    in
      (#inEntryBlock cx) := false;
      LlvmEmit.emitLine cx
        ("switch " ^ ty ^ " " ^ value ^ ", label %" ^ defaultLabel ^
         " [ " ^ casesText ^ " ]")
    end

  fun retVoid (cx : LlvmCtx.t) =
    ( (#inEntryBlock cx) := false
    ; LlvmEmit.emitLine cx "ret void"
    )

  fun ret (cx : LlvmCtx.t, ty : string, value : string) =
    ( (#inEntryBlock cx) := false
    ; LlvmEmit.emitLine cx ("ret " ^ ty ^ " " ^ value)
    )

  fun unreachable (cx : LlvmCtx.t) =
    ( (#inEntryBlock cx) := false
    ; LlvmEmit.emitLine cx "unreachable"
    )

  fun stackSlot (cx : LlvmCtx.t, prefix : string, text : string) =
    let
      val register = withReg (cx, prefix, text)
      val _ =
        if not (!(#inEntryBlock cx)) then (#hasDynamicAlloca cx) := true
        else ()
    in
      register
    end

  fun alloca (cx : LlvmCtx.t, prefix : string, ty : string) =
    stackSlot (cx, prefix, "alloca " ^ ty)

  fun allocaArray (cx : LlvmCtx.t, prefix : string, ty : string,
                   count : string) =
    stackSlot (cx, prefix, "alloca " ^ ty ^ ", i64 " ^ count)

  fun allocaEntry (cx : LlvmCtx.t, prefix : string, ty : string) =
    let
      val register = LlvmEmit.fresh cx prefix
    in
      LlvmEmit.hoistAlloca cx (register ^ " = alloca " ^ ty);
      register
    end

  fun load (cx : LlvmCtx.t, prefix : string, ty : string, pointer : string) =
    withReg (cx, prefix, "load " ^ ty ^ ", ptr " ^ pointer)

  fun loadAligned (cx : LlvmCtx.t, prefix : string, ty : string,
                   pointer : string, alignment : string) =
    withReg (cx, prefix,
             "load " ^ ty ^ ", ptr " ^ pointer ^ ", align " ^ alignment)

  fun store (cx : LlvmCtx.t, ty : string, value : string, pointer : string) =
    LlvmEmit.emitLine cx ("store " ^ ty ^ " " ^ value ^ ", ptr " ^ pointer)

  fun storeAligned (cx : LlvmCtx.t, ty : string, value : string,
                    pointer : string, alignment : string) =
    LlvmEmit.emitLine cx
      ("store " ^ ty ^ " " ^ value ^ ", ptr " ^ pointer ^
       ", align " ^ alignment)

  fun call (cx : LlvmCtx.t, prefix : string, resultTy : string,
            callee : string, arguments : string) =
    ( noteCall (cx, callee, arguments)
    ; withReg (cx, prefix,
               "call " ^ resultTy ^ " @" ^ callee ^ "(" ^ arguments ^ ")")
    )

  fun callVoid (cx : LlvmCtx.t, callee : string, arguments : string) =
    ( noteCall (cx, callee, arguments)
    ; LlvmEmit.emitLine cx ("call void @" ^ callee ^ "(" ^ arguments ^ ")")
    )

  fun typeSizeExpr (typeName : string) : string =
    "ptrtoint (ptr getelementptr (%" ^ typeName ^
    ", ptr null, i32 1) to i64)"

  fun typeSizeConst (typeName : string) : string =
    "i64 " ^ typeSizeExpr typeName

  fun ownerRecycleBlock (cx : LlvmCtx.t, owner : string, block : string,
                         size : string) =
    callVoid (cx, "yack_owner_recycle_block",
              "ptr " ^ owner ^ ", ptr " ^ block ^ ", i64 " ^ size)

  fun freeCell (cx : LlvmCtx.t, typeName : string, ptrText : string) =
    callVoid (cx, "yack_cell_free", "ptr " ^ ptrText ^ ", " ^ typeSizeConst typeName)

  fun allocCell (cx : LlvmCtx.t, prefix : string, typeName : string) : string =
    call (cx, prefix, "ptr", "yack_cell_alloc", typeSizeConst typeName)

  fun callVariadic (cx : LlvmCtx.t, prefix : string, resultTy : string,
                    functionTy : string, callee : string,
                    arguments : string) =
    ( noteCall (cx, callee, arguments)
    ; withReg (cx, prefix,
               "call " ^ resultTy ^ " " ^ functionTy ^ " @" ^ callee ^
               "(" ^ arguments ^ ")")
    )

  fun callDiscard (cx : LlvmCtx.t, resultTy : string, callee : string,
                   arguments : string) =
    ( noteCall (cx, callee, arguments)
    ; LlvmEmit.emitLine cx
        ("call " ^ resultTy ^ " @" ^ callee ^ "(" ^ arguments ^ ")")
    )

  fun callVariadicDiscard (cx : LlvmCtx.t, resultTy : string,
                           functionTy : string, callee : string,
                           arguments : string) =
    ( noteCall (cx, callee, arguments)
    ; LlvmEmit.emitLine cx
        ("call " ^ resultTy ^ " " ^ functionTy ^ " @" ^ callee ^
         "(" ^ arguments ^ ")")
    )

  fun callValue (cx : LlvmCtx.t, prefix : string, resultTy : string,
                 calleeText : string, arguments : string) =
    ( noteCall (cx, "", arguments)
    ; withReg (cx, prefix,
               "call " ^ resultTy ^ " " ^ calleeText ^ "(" ^ arguments ^ ")")
    )

  fun callValueDiscard (cx : LlvmCtx.t, resultTy : string,
                        calleeText : string, arguments : string) =
    ( noteCall (cx, "", arguments)
    ; LlvmEmit.emitLine cx
        ("call " ^ resultTy ^ " " ^ calleeText ^ "(" ^ arguments ^ ")")
    )

  fun tailCall (cx : LlvmCtx.t, prefix : string, resultTy : string,
                callee : string, arguments : string) =
    ( noteCall (cx, callee, arguments)
    ; withReg (cx, prefix,
               "tail call " ^ resultTy ^ " @" ^ callee ^ "(" ^ arguments ^ ")")
    )

  fun tailCallVoid (cx : LlvmCtx.t, callee : string, arguments : string) =
    ( noteCall (cx, callee, arguments)
    ; LlvmEmit.emitLine cx ("tail call void @" ^ callee ^ "(" ^ arguments ^ ")")
    )

  fun getelementptr (cx : LlvmCtx.t, prefix : string, ty : string,
                     base : string, indices : (string * string) list) =
    let
      val indexText =
        String.concat
          (List.map
             (fn (indexTy, value) => ", " ^ indexTy ^ " " ^ value)
             indices)
    in
      withReg (cx, prefix,
               "getelementptr " ^ ty ^ ", ptr " ^ base ^ indexText)
    end

  fun getelementptrInbounds (cx : LlvmCtx.t, prefix : string, ty : string,
                             base : string,
                             indices : (string * string) list) =
    let
      val indexText =
        String.concat
          (List.map
             (fn (indexTy, value) => ", " ^ indexTy ^ " " ^ value)
             indices)
    in
      withReg (cx, prefix,
               "getelementptr inbounds " ^ ty ^ ", ptr " ^ base ^ indexText)
    end

  fun regionClear (cx : LlvmCtx.t, region : string) =
    let
      val sp =
        getelementptr (cx, "region.clear.sp", "%yack.region", region,
                       [ ("i32", "0"), ("i32", "0") ])
    in
      store (cx, "ptr", "null", sp)
    end

  fun binop (cx : LlvmCtx.t, prefix : string, mnemonic : string, ty : string,
             left : string, right : string) =
    withReg (cx, prefix,
             mnemonic ^ " " ^ ty ^ " " ^ left ^ ", " ^ right)

  fun add (cx : LlvmCtx.t, prefix : string, ty : string, left : string,
           right : string) =
    binop (cx, prefix, "add", ty, left, right)

  fun sub (cx : LlvmCtx.t, prefix : string, ty : string, left : string,
           right : string) =
    binop (cx, prefix, "sub", ty, left, right)

  fun mul (cx : LlvmCtx.t, prefix : string, ty : string, left : string,
           right : string) =
    binop (cx, prefix, "mul", ty, left, right)

  fun sdiv (cx : LlvmCtx.t, prefix : string, ty : string, left : string,
            right : string) =
    binop (cx, prefix, "sdiv", ty, left, right)

  fun srem (cx : LlvmCtx.t, prefix : string, ty : string, left : string,
            right : string) =
    binop (cx, prefix, "srem", ty, left, right)

  fun udiv (cx : LlvmCtx.t, prefix : string, ty : string, left : string,
            right : string) =
    binop (cx, prefix, "udiv", ty, left, right)

  fun urem (cx : LlvmCtx.t, prefix : string, ty : string, left : string,
            right : string) =
    binop (cx, prefix, "urem", ty, left, right)

  fun andb (cx : LlvmCtx.t, prefix : string, ty : string, left : string,
            right : string) =
    binop (cx, prefix, "and", ty, left, right)

  fun orb (cx : LlvmCtx.t, prefix : string, ty : string, left : string,
           right : string) =
    binop (cx, prefix, "or", ty, left, right)

  fun xorb (cx : LlvmCtx.t, prefix : string, ty : string, left : string,
            right : string) =
    binop (cx, prefix, "xor", ty, left, right)

  fun shl (cx : LlvmCtx.t, prefix : string, ty : string, left : string,
           right : string) =
    binop (cx, prefix, "shl", ty, left, right)

  fun fneg (cx : LlvmCtx.t, prefix : string, ty : string, value : string) =
    withReg (cx, prefix, "fneg " ^ ty ^ " " ^ value)

  fun icmp (cx : LlvmCtx.t, prefix : string, predicate : string, ty : string,
            left : string, right : string) =
    withReg (cx, prefix,
             "icmp " ^ predicate ^ " " ^ ty ^ " " ^ left ^ ", " ^ right)

  fun regionEnsure (cx : LlvmCtx.t, region : string, dest : string) =
    callVoid (cx, "yack_region_ensure", "ptr " ^ region ^ ", ptr " ^ dest)

  fun typeSizeEq (cx : LlvmCtx.t, prefix : string, typeA : string,
                  typeB : string) =
    icmp (cx, prefix, "eq", "i64", typeSizeExpr typeA, typeSizeExpr typeB)

  fun fcmp (cx : LlvmCtx.t, prefix : string, predicate : string, ty : string,
            left : string, right : string) =
    withReg (cx, prefix,
             "fcmp " ^ predicate ^ " " ^ ty ^ " " ^ left ^ ", " ^ right)

  fun select (cx : LlvmCtx.t, prefix : string, condition : string,
              ty : string, ifTrue : string, ifFalse : string) =
    withReg (cx, prefix,
             "select i1 " ^ condition ^ ", " ^ ty ^ " " ^ ifTrue ^
             ", " ^ ty ^ " " ^ ifFalse)

  fun cast (cx : LlvmCtx.t, prefix : string, mnemonic : string,
            fromTy : string, value : string, toTy : string) =
    withReg (cx, prefix,
             mnemonic ^ " " ^ fromTy ^ " " ^ value ^ " to " ^ toTy)

  fun sext (cx : LlvmCtx.t, prefix : string, fromTy : string, value : string,
            toTy : string) =
    cast (cx, prefix, "sext", fromTy, value, toTy)

  fun zext (cx : LlvmCtx.t, prefix : string, fromTy : string, value : string,
            toTy : string) =
    cast (cx, prefix, "zext", fromTy, value, toTy)

  fun trunc (cx : LlvmCtx.t, prefix : string, fromTy : string,
             value : string, toTy : string) =
    cast (cx, prefix, "trunc", fromTy, value, toTy)

  fun sitofp (cx : LlvmCtx.t, prefix : string, fromTy : string,
              value : string, toTy : string) =
    cast (cx, prefix, "sitofp", fromTy, value, toTy)

  fun fptrunc (cx : LlvmCtx.t, prefix : string, fromTy : string,
               value : string, toTy : string) =
    cast (cx, prefix, "fptrunc", fromTy, value, toTy)

  fun fpext (cx : LlvmCtx.t, prefix : string, fromTy : string,
             value : string, toTy : string) =
    cast (cx, prefix, "fpext", fromTy, value, toTy)

  fun ptrtoint (cx : LlvmCtx.t, prefix : string, fromTy : string,
                value : string, toTy : string) =
    cast (cx, prefix, "ptrtoint", fromTy, value, toTy)

  fun inttoptr (cx : LlvmCtx.t, prefix : string, fromTy : string,
                value : string, toTy : string) =
    cast (cx, prefix, "inttoptr", fromTy, value, toTy)

  fun storageSize (cx : LlvmCtx.t, prefix : string, storage : string) =
    ptrtoint (cx, prefix, "ptr",
              "getelementptr (" ^ storage ^ ", ptr null, i32 1)", "i64")

  fun chanNodeTy (payloadTy : string) = "{ ptr, " ^ payloadTy ^ " }"

  fun chanPayloadPtr (cx : LlvmCtx.t, prefix : string, payloadTy : string,
                      node : string) =
    getelementptr (cx, prefix, chanNodeTy payloadTy, node,
                   [("i32", "0"), ("i32", "1")])

  fun mallocOrAbort (cx : LlvmCtx.t, prefix : string, size : string,
                     oomLabel : string, okLabel : string) =
    let
      val slot = call (cx, prefix, "ptr", "malloc", "i64 " ^ size)
      val isNull = icmp (cx, prefix ^ ".null", "eq", "ptr", slot, "null")
      val _ = condBr (cx, isNull, oomLabel, okLabel)
    in
      slot
    end

  fun extractvalue (cx : LlvmCtx.t, prefix : string, ty : string,
                    value : string, index : int) =
    withReg (cx, prefix,
             "extractvalue " ^ ty ^ " " ^ value ^ ", " ^ Int.toString index)

  fun extractvaluePath (cx : LlvmCtx.t, prefix : string, ty : string,
                        value : string, path : int list) =
    let
      val indexText =
        String.concat
          (List.map (fn index => ", " ^ Int.toString index) path)
    in
      withReg (cx, prefix, "extractvalue " ^ ty ^ " " ^ value ^ indexText)
    end

  fun insertvalue (cx : LlvmCtx.t, prefix : string, ty : string,
                   aggregate : string, valueTy : string, value : string,
                   index : int) =
    withReg (cx, prefix,
             "insertvalue " ^ ty ^ " " ^ aggregate ^ ", " ^ valueTy ^ " " ^
             value ^ ", " ^ Int.toString index)

  fun phi (cx : LlvmCtx.t, prefix : string, ty : string,
           incoming : (string * string) list) =
    let
      val incomingText =
        String.concatWith ", "
          (List.map
             (fn (value, predecessor) =>
                "[ " ^ value ^ ", %" ^ predecessor ^ " ]")
             incoming)
    in
      withReg (cx, prefix, "phi " ^ ty ^ " " ^ incomingText)
    end
end

structure Str =
struct
  val ty = LlvmTypes.stringTy

  fun data (cx : LlvmCtx.t, value : string) =
    LlvmBuild.extractvalue (cx, "str.data", ty, value, 0)

  fun length (cx : LlvmCtx.t, value : string) =
    LlvmBuild.extractvalue (cx, "str.len", ty, value, 1)

  fun owned (cx : LlvmCtx.t, value : string) =
    LlvmBuild.extractvalue (cx, "str.owned", ty, value, 2)

  fun make (cx : LlvmCtx.t, memory : string, length : string,
            owned : string) =
    let
      val v0 =
        LlvmBuild.insertvalue (cx, "str.make.v0", ty, "undef", "ptr",
                               memory, 0)
      val v1 =
        LlvmBuild.insertvalue (cx, "str.make.v1", ty, v0, "i64", length, 1)
    in
      LlvmBuild.insertvalue (cx, "str.make.v2", ty, v1, "i1", owned, 2)
    end

  fun drop (cx : LlvmCtx.t, value : string) =
    LlvmBuild.callVoid (cx, "yack_drop_string", ty ^ " " ^ value)

  fun order (cx : LlvmCtx.t, left : string, right : string) =
    let
      val leftData = data (cx, left)
      val rightData = data (cx, right)
      val leftLength = length (cx, left)
      val rightLength = length (cx, right)
      val leftShorter =
        LlvmBuild.icmp (cx, "str.ordshorter", "slt", "i64",
                        leftLength, rightLength)
      val common =
        LlvmBuild.select (cx, "str.ordcommon", leftShorter, "i64",
                          leftLength, rightLength)
      val bytes =
        LlvmBuild.call (cx, "str.ordbytes", "i32", "memcmp",
                        "ptr " ^ leftData ^ ", ptr " ^ rightData ^
                        ", i64 " ^ common)
      val leftLonger =
        LlvmBuild.icmp (cx, "str.ordlonger", "sgt", "i64",
                        leftLength, rightLength)
      val lengthOrder =
        LlvmBuild.select
          (cx, "str.ordlenorder", leftShorter, "i32", "-1",
           LlvmBuild.select (cx, "str.ordlenorder2", leftLonger, "i32",
                             "1", "0"))

      val differentBytes =
        LlvmBuild.icmp (cx, "str.orddiffers", "ne", "i32", bytes, "0")
    in
      LlvmBuild.select (cx, "str.ordresult", differentBytes, "i32",
                        bytes, lengthOrder)
    end
end
