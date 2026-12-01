structure LlvmClosure =
struct
  open LlvmTypes
  structure B = LlvmBuild

  val blockTy = "{ ptr, ptr }"

  val dynamicBlockTy = "{ ptr, ptr, ptr }"

  fun isClosureType ty =
    case ty of
      Ir.TClosure _ => true
    | _ => false

  fun blockName name = "$fnclo." ^ name
  fun blockRef name = "@" ^ blockName name
  fun adapterName name = "$fnadapt." ^ name

  fun blockDeclaration (name, _) =
    B.constantGlobal
      ( blockName name
      , blockTy
      , "{ ptr @" ^ adapterName name ^ ", ptr null }"
      )

  fun closureShape ty =
    case ty of
      Ir.TClosure (_, params, result) => (params, result)
    | _ => raise Fail "LlvmClosure.register: not a closure type"

  fun register (cx : LlvmCtx.t, name : string, ty : Ir.ty) =
    let
      val entries = #fnClosures cx
    in
      case List.find (fn (candidate, _) => candidate = name) (!entries) of
        NONE => entries := (name, ty) :: !entries
      | SOME (_, known) =>
          if closureShape known = closureShape ty then ()
          else
            raise Fail
              ("LlvmClosure.register: `" ^ name ^
               "` converted with two different closure shapes")
    end

  fun registrations (cx : LlvmCtx.t) = List.rev (!(#fnClosures cx))

  fun declarations (cx : LlvmCtx.t) =
    List.map blockDeclaration (registrations cx)

  fun blockGrade ty =
    case ty of
      Ir.TClosure (grade, _, _) => grade
    | _ => Ir.AtMost

  fun allocBlock (cx : LlvmCtx.t, grade : Ir.grade, size : string) =
    if #stackMode cx then
      B.call (cx, "clo", "ptr", "yack_root_alloc", "i64 " ^ size)
    else if grade = Ir.Once then
      B.call (cx, "clo", "ptr", "yack_alloc", "i64 " ^ size)
    else
      B.call (cx, "clo", "ptr", "yack_cell_alloc", "i64 " ^ size)

  fun freeBlockAt (cx : LlvmCtx.t, grade : Ir.grade, block : string,
                   size : string) =
    if #stackMode cx then
      B.ownerRecycleBlock (cx, "@yack_root_region", block, size)
    else if grade = Ir.Once then
      B.callVoid (cx, "yack_free", "ptr " ^ block)
    else
      B.callVoid (cx, "yack_cell_free", "ptr " ^ block ^ ", i64 " ^ size)

  fun parameterTy ty = if isUnit ty then "i8" else llvmTy ty

  fun closureTypes ty =
    case ty of
      Ir.TClosure (_, params, result) => (params, result)
    | _ =>
        raise Fail
          ("LlvmClosure: not a closure type (`" ^ Ir.tyToString ty ^ "`)")

  fun signatureKey (params, result) =
    String.concatWith "|" (llvmTy result :: List.map parameterTy params)

  fun registerDynamic (cx : LlvmCtx.t, ty : Ir.ty) =
    let
      val entries = #dynAdapters cx
      val (params, result) = closureTypes ty
      val key = signatureKey (params, result)
    in
      case List.find (fn (_, knownKey, _) => knownKey = key) (!entries) of
        SOME (name, _, _) => name
      | NONE =>
          let
            val name = "$dynadapt." ^ Int.toString (List.length (!entries))
          in
            entries := (name, key, ty) :: !entries;
            name
          end
    end

  fun dynamicRegistrations (cx : LlvmCtx.t) =
    List.rev (!(#dynAdapters cx))

  fun markFreeing (cx : LlvmCtx.t, name : string) =
    if List.exists (fn candidate => candidate = name)
         (!(#dynFreeAdapters cx))
    then ()
    else (#dynFreeAdapters cx) := name :: !(#dynFreeAdapters cx)

  fun adapterFrees (cx : LlvmCtx.t, name : string) =
    List.exists (fn candidate => candidate = name) (!(#dynFreeAdapters cx))

  fun dynDropName grade =
    if grade = Ir.Once then "$dyndrop.once" else "$dyndrop.atmost"

  fun dynamic (cx : LlvmCtx.t) (escaping : bool, codeValue : value,
                               ty : Ir.ty) =
    let
      val name = registerDynamic (cx, ty)
      val grade = blockGrade ty
      val slot =
        if escaping then
          let
            val size = B.storageSize (cx, "dyn.size", dynamicBlockTy)
            val _ = markFreeing (cx, name)
            val _ =
              if grade = Ir.Once then
                (#dynOnceDropNeeded cx) := true
              else
                (#dynAtMostDropNeeded cx) := true
          in
            allocBlock (cx, grade, size)
          end
        else
          B.allocaEntry (cx, "dynblock", dynamicBlockTy)
      fun field index =
        B.getelementptrInbounds
          (cx, "dyn.field", dynamicBlockTy, slot,
           [ ("i32", "0"), ("i32", Int.toString index) ])

      val _ = B.store (cx, "ptr", "@" ^ name, field 0)
      val _ = B.store (cx, "ptr",
                       if escaping then "@" ^ dynDropName grade else "null",
                       field 1)
      val _ = B.store (cx, "ptr", #text codeValue, field 2)
    in
      { text = slot, ty = ty, const = false }
    end

  fun adaptArguments (cx : LlvmCtx.t)
      (escapingAt : int -> bool)
      (values : value list, destinations : Ir.ty list) =
    let
      fun loop (index, value :: rest, destination :: more) =
            ( if isClosureType destination andalso
                 not (isClosureType (#ty value))
              then dynamic cx (escapingAt index, value, destination)
              else value
            ) :: loop (index + 1, rest, more)
        | loop (_, values, _) = values
    in
      loop (0, values, destinations)
    end

  fun dropBlock (cx : LlvmCtx.t, block : string) =
    let

      val hookPtr =
        B.getelementptrInbounds (cx, "clo.drop.p", "{ ptr, ptr }", block,
                                 [ ("i32", "0"), ("i32", "1") ])
      val hook = B.load (cx, "clo.drop", "ptr", hookPtr)
      val hasHook =
        B.icmp (cx, "clo.drophas", "ne", "ptr", hook, "null")
      val dropLabel = LlvmEmit.freshLabel cx "clo.drop"
      val doneLabel = LlvmEmit.freshLabel cx "clo.drop.done"
    in
      B.condBr (cx, hasHook, dropLabel, doneLabel);
      B.label (cx, dropLabel);
      B.callValueDiscard (cx, "void", hook, "ptr " ^ block);
      B.br (cx, doneLabel);
      B.label (cx, doneLabel)
    end

  fun callArguments { stackMode, region, dest, block, arguments } =
    let
      val parts =
        (if stackMode then [region, dest] else [])
        @ (case block of NONE => [] | SOME text => ["ptr " ^ text])
        @ (if arguments = "" then [] else [arguments])
    in
      String.concatWith ", " parts
    end

  fun code (cx : LlvmCtx.t, prefix : string, block : string) =
    B.load (cx, prefix, "ptr", block)

  fun beginAdapter (cx : LlvmCtx.t, functionName : string) =
    ( (#currentFunctionName cx) := functionName
    ; (#currentIsRecursive cx) := false
    ; (#currentNeedsRegion cx) := false
    ; (#selfLoop cx) := NONE
    ; (#arenaMarks cx) := []
    ; (#reuseTokens cx) := []
    ; (#addressTaken cx) := StringSet.create 1
    ; (#entryAllocas cx) := []
    ; (#inEntryBlock cx) := false
    ; (#hasDynamicAlloca cx) := false
    )

  fun endAdapter (cx : LlvmCtx.t) =
    ( B.raw (cx, "}")
    ; LlvmEmit.flushEntryAllocas cx
    )

  fun indexedParams params =
    ListPair.zip (List.tabulate (List.length params, fn index => index), params)

  fun parameterText (index, paramTy) =
    parameterTy paramTy ^ " %arg" ^ Int.toString index

  fun adapterParameters (cx : LlvmCtx.t, params) =
    let
      val parametersText =
        String.concatWith ", " (List.map parameterText (indexedParams params))
      val afterBlock =
        if parametersText = "" then "ptr %block"
        else "ptr %block, " ^ parametersText
    in
      if not (#stackMode cx) then afterBlock
      else "ptr %region, ptr %dest, " ^ afterBlock
    end

  fun forwardedArguments params =
    String.concatWith ", " (List.map parameterText (indexedParams params))

  fun rawDefine (cx : LlvmCtx.t, name : string, params, result) =

    ( beginAdapter (cx, name)
    ; B.raw
        (cx, "define " ^ llvmTy result ^ " @" ^ name ^ "(" ^
             adapterParameters (cx, params) ^ ") {")
    ; B.label (cx, "entry")
    )

  fun emitAdapter (cx : LlvmCtx.t, (name, ty)) =
    let
      val (params, result) =
        case ty of
          Ir.TClosure (_, params, result) => (params, result)
        | _ =>
            raise Fail
              ("LlvmClosure.emitAdapter: `" ^ name ^
               "` is not a closure type")
      val callArgumentsText =
        callArguments
          { stackMode = #stackMode cx
          , region = "ptr %region"
          , dest = "ptr %dest"
          , block = NONE
          , arguments = forwardedArguments params
          }
      val _ = rawDefine (cx, adapterName name, params, result)
      val _ =
        if isUnit result then
          ( B.callVoid (cx, name, callArgumentsText)
          ; B.retVoid cx
          )
        else
          B.ret
            ( cx
            , llvmTy result
            , B.call (cx, "fnadapt.result", llvmTy result, name,
                      callArgumentsText)
            )
    in
      endAdapter cx
    end

  fun emitDynamicAdapter (cx : LlvmCtx.t, (name, _, ty)) =
    let
      val (params, result) = closureTypes ty
      val _ = rawDefine (cx, name, params, result)
      val functionPointer =
        B.getelementptrInbounds
          (cx, "dyn.fnp", dynamicBlockTy, "%block",
           [ ("i32", "0"), ("i32", "2") ])
      val codePointer =
        B.load (cx, "dyn.code", "ptr", functionPointer)
      val callArgumentsText =
        callArguments
          { stackMode = #stackMode cx
          , region = "ptr %region"
          , dest = "ptr %dest"
          , block = NONE
          , arguments = forwardedArguments params
          }

      fun freeIfOwned () =
        if not (adapterFrees (cx, name)) then ()
        else
          let
            val hookPtr =
              B.getelementptrInbounds
                (cx, "dyn.drop.p", dynamicBlockTy, "%block",
                 [ ("i32", "0"), ("i32", "1") ])
            val hook = B.load (cx, "dyn.drop", "ptr", hookPtr)
            val hasHook =
              B.icmp (cx, "dyn.drophas", "ne", "ptr", hook, "null")
            val freeLabel = LlvmEmit.freshLabel cx "dyn.free"
            val doneLabel = LlvmEmit.freshLabel cx "dyn.free.done"
          in
            B.condBr (cx, hasHook, freeLabel, doneLabel);
            B.label (cx, freeLabel);
            B.callValueDiscard (cx, "void", hook, "ptr %block");
            B.br (cx, doneLabel);
            B.label (cx, doneLabel)
          end
      val _ =
        if isUnit result then
          ( B.callValueDiscard (cx, "void", codePointer, callArgumentsText)
          ; freeIfOwned ()
          ; B.retVoid cx
          )
        else
          let
            val value =
              B.callValue (cx, "dyn.result", llvmTy result, codePointer,
                           callArgumentsText)
          in
            freeIfOwned ();
            B.ret (cx, llvmTy result, value)
          end
    in
      endAdapter cx
    end

  fun emitDynamicDrop (cx : LlvmCtx.t, grade : Ir.grade) =
    let
      val name = dynDropName grade
      val _ = beginAdapter (cx, name)
      val _ = B.raw (cx, "define void @" ^ name ^ "(ptr %block) {")
      val _ = B.label (cx, "entry")
      val size = B.storageSize (cx, "dyn.size", dynamicBlockTy)
      val _ = freeBlockAt (cx, grade, "%block", size)
      val _ = B.retVoid cx
    in
      endAdapter cx
    end

  fun capturingSignatureName index = "$clo." ^ Int.toString index
  fun capturingDropName index = "$clodrop." ^ Int.toString index

  fun registerCapturing (cx : LlvmCtx.t, lam : string, ty : Ir.ty,
                         captureTys : Ir.ty list) =
    let
      val entries = #capturingClosures cx
    in
      case List.find (fn (candidate, _, _, _) => candidate = lam) (!entries) of
        SOME (_, _, known, index) =>
          ( if known = captureTys then ()
            else
              raise Fail
                ("LlvmClosure.registerCapturing: `" ^ lam ^
                 "` captured with two different shapes")
          ; index
          )
      | NONE =>
          let
            val index = List.length (!entries)
          in
            entries := (lam, ty, captureTys, index) :: !entries;
            index
          end
    end

  fun capturingRegistrations (cx : LlvmCtx.t) =
    List.rev (!(#capturingClosures cx))

  fun capturingBlockTy captureTys =
    "{ ptr, ptr" ^
    String.concatWith "" (List.map (fn ty => ", " ^ storageTy ty) captureTys) ^
    " }"

  fun blockFieldTy ty = storageTy ty

  fun storedText (value : value) =
    if isUnit (#ty value) then "0" else #text value

  fun capturing (cx : LlvmCtx.t) (lam : string, ty : Ir.ty,
                                  values : value list) =
      let
        val captureTys = List.map #ty values
        val index = registerCapturing (cx, lam, ty, captureTys)
        val blockTy = capturingBlockTy captureTys
        val size = B.storageSize (cx, "clo.size", blockTy)
        val block = allocBlock (cx, blockGrade ty, size)
        fun field fieldIndex =
          B.getelementptrInbounds
            (cx, "clo.field", blockTy, block,
             [ ("i32", "0"), ("i32", Int.toString fieldIndex) ])
        val _ =
          B.store (cx, "ptr", "@" ^ capturingSignatureName index, field 0)
        val _ =
          B.store (cx, "ptr", "@" ^ capturingDropName index, field 1)
        val _ =
          ListPair.app
            (fn ((value, captureTy), position) =>
              B.store (cx, blockFieldTy captureTy, storedText value,
                       field (2 + position)))
            (ListPair.zip (values, captureTys),
             List.tabulate (List.length values, fn i => i))
      in
        { text = block, ty = ty, const = false }
      end

  fun loadCaptures (cx : LlvmCtx.t, blockTy, captureTys) =
    ListPair.map
      (fn (captureTy, position) =>
        let
          val address =
            B.getelementptrInbounds
              (cx, "clo.capture.p", blockTy, "%block",
               [ ("i32", "0"), ("i32", Int.toString (2 + position)) ])
          val text =
            B.load (cx, "clo.capture", blockFieldTy captureTy, address)
        in
          (captureTy, text)
        end)
      (captureTys, List.tabulate (List.length captureTys, fn i => i))

  fun freeBlock (cx : LlvmCtx.t, grade : Ir.grade, blockTy) =
    let val size = B.storageSize (cx, "clo.size", blockTy)
    in
      freeBlockAt (cx, grade, "%block", size)
    end

  fun captureArguments captures =
    String.concatWith ", "
      (List.map
         (fn (captureTy, text) =>
           blockFieldTy captureTy ^ " " ^ text)
         captures)

  fun emitCapturingCall (cx : LlvmCtx.t, (lam, ty, captureTys, index)) =
    let
      val (params, result) = closureTypes ty
      val blockTy = capturingBlockTy captureTys
      val name = capturingSignatureName index
      val _ = rawDefine (cx, name, params, result)
      val captures = loadCaptures (cx, blockTy, captureTys)
      val _ = freeBlock (cx, blockGrade ty, blockTy)
      val forwarded =
        forwardedArguments params
      val captureText = captureArguments captures
      val argumentsText =
        callArguments
          { stackMode = #stackMode cx
          , region = "ptr %region"
          , dest = "ptr %dest"
          , block = NONE
          , arguments =
              if captureText = "" then forwarded
              else if forwarded = "" then captureText
              else forwarded ^ ", " ^ captureText
          }
      val _ =
        if isUnit result then
          ( B.callVoid (cx, lam, argumentsText)
          ; B.retVoid cx
          )
        else
          B.ret
            ( cx
            , llvmTy result
            , B.call (cx, "clo.call", llvmTy result, lam, argumentsText)
            )
    in
      endAdapter cx
    end

  fun emitCapturingDrop
        ( needsDrop : Ir.ty -> bool
        , dropValue : LlvmCtx.t -> value * Ir.ty -> unit
        , cx : LlvmCtx.t, (_, ty, captureTys, index)) =
    let
      val blockTy = capturingBlockTy captureTys
      val _ = beginAdapter (cx, capturingDropName index)
      val _ =
        B.raw
          (cx, "define void @" ^ capturingDropName index ^
               "(ptr %block) {")
      val _ = B.label (cx, "entry")
      val captures = loadCaptures (cx, blockTy, captureTys)

      val _ =
        List.app
          (fn (captureTy, text) =>
            if needsDrop captureTy then
              dropValue cx ({ text = text, ty = captureTy, const = false },
                            captureTy)
            else ())
          captures
      val _ = freeBlock (cx, blockGrade ty, blockTy)
      val _ = B.retVoid cx
    in
      endAdapter cx
    end

end
