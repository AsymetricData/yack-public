structure LlvmModule =
struct
  open LlvmTypes

  fun discoverMain (functions : Ir.funDef list) =
    List.find
      (fn ({sourceName, ...} : Ir.funDef) => sourceName = "main")
      functions

  fun assemble (cx : LlvmCtx.t, program : Ir.program,
                reserve : Int64.int, debugAlloc : bool) =
    let
      val functions = #functions program
      val externs = #externs program
      val mode = #mode cx
      val datatypes = #datatypes cx
      val stackMode = #stackMode cx
      val lines = #lines cx
      val stringLiterals = #stringLiterals cx

      fun dataStructTy definition = LlvmValue.dataStructTy cx definition

      fun llvmEscape text = LlvmEmit.llvmEscape cx text

      fun findMain () = discoverMain functions

      val dataDeclarations =
        List.map
          (fn definition =>
            "%" ^ #name definition ^ " = type " ^
            dataStructTy definition)
          datatypes

      val nullaryDeclarations =
        List.concat
          (List.map
             (fn definition =>
               let
                 fun loop (tag, constructors, acc) =
                   case constructors of
                     [] => List.rev acc
                   | (_, SOME _) :: rest =>
                       loop (tag + 1, rest, acc)
                   | (_, NONE) :: rest =>
                       let
                         val initializer =
                           LlvmData.unitInitializer (definition, tag)
                         val name =
                           "@yack_unit_" ^ #name definition ^ "_" ^
                           Int.toString tag
                       in
                         loop
                           ( tag + 1
                           , rest
                           , (name ^ " = global " ^
                              dataStructTy definition ^ " " ^ initializer) :: acc
                           )
                       end
               in
                 loop (0, #constructors definition, [])
               end)
             datatypes)

      val stringDeclarations =
        List.map
          (fn (name, text) =>
            "@" ^ name ^ " = private unnamed_addr constant [" ^
            Int.toString (String.size text + 1) ^ " x i8] c\"" ^
            llvmEscape text ^ "\\00\"")
          (!stringLiterals)

      val closureDeclarations = LlvmClosure.declarations cx

      val stringRuntime =
        [ ("define " ^ LlvmTypes.stringTy ^ " @yack_copy_string(" ^ LlvmTypes.stringTy ^ " %value) {")
        , "entry:"
        , ("  %data = extractvalue " ^ LlvmTypes.stringTy ^ " %value, 0")
        , ("  %len = extractvalue " ^ LlvmTypes.stringTy ^ " %value, 1")
        , ("  %owned = extractvalue " ^ LlvmTypes.stringTy ^ " %value, 2")
        , "  br i1 %owned, label %copy, label %done"
        , "copy:"
        , "  %size = add i64 %len, 1"
        , "  %mem = call ptr @yack_string_alloc(i64 %size)"
        , "  call ptr @memcpy(ptr %mem, ptr %data, i64 %len)"
        , "  %end = getelementptr i8, ptr %mem, i64 %len"
        , "  store i8 0, ptr %end"
        , ("  %v0 = insertvalue " ^ LlvmTypes.stringTy ^ " undef, ptr %mem, 0")
        , ("  %v1 = insertvalue " ^ LlvmTypes.stringTy ^ " %v0, i64 %len, 1")
        , ("  %v2 = insertvalue " ^ LlvmTypes.stringTy ^ " %v1, i1 true, 2")
        , ("  ret " ^ LlvmTypes.stringTy ^ " %v2")
        , "done:"
        , ("  ret " ^ LlvmTypes.stringTy ^ " %value")
        , "}"
        , ""
        , ("define void @yack_drop_string(" ^ LlvmTypes.stringTy ^ " %value) {")
        , "entry:"
        , ("  %data = extractvalue " ^ LlvmTypes.stringTy ^ " %value, 0")
        , ("  %owned = extractvalue " ^ LlvmTypes.stringTy ^ " %value, 2")
        , "  br i1 %owned, label %free, label %done"
        , "free:"
        ]
        @ (if stackMode then

             [ ("  call void @yack_root_recycle_string(" ^ LlvmTypes.stringTy ^ " %value)")
             ]
           else
             [ "  call void @yack_free(ptr %data)" ])
        @ [ "  br label %done"
        , "done:"
        , "  ret void"
        , "}"
        , ""
        , ("define i64 @yack_hash_string(" ^ LlvmTypes.stringTy ^ " %value) {")
        , "entry:"
        , ("  %data = extractvalue " ^ LlvmTypes.stringTy ^ " %value, 0")
        , ("  %length = extractvalue " ^ LlvmTypes.stringTy ^ " %value, 1")
        , "  br label %loop"
        , "loop:"
        , "  %index = phi i64 [ 0, %entry ], [ %next, %body ]"
        , "  %hash = phi i64 [ 14695981039346656037, %entry ], [ %mixed, %body ]"
        , "  %more = icmp ult i64 %index, %length"
        , "  br i1 %more, label %body, label %done"
        , "body:"
        , "  %address = getelementptr i8, ptr %data, i64 %index"
        , "  %byte = load i8, ptr %address"
        , "  %wide = zext i8 %byte to i64"
        , "  %xored = xor i64 %hash, %wide"
        , "  %mixed = mul i64 %xored, 1099511628211"
        , "  %next = add i64 %index, 1"
        , "  br label %loop"
        , "done:"
        , "  ret i64 %hash"
        , "}"
        , ""
        , ("define " ^ LlvmTypes.stringTy ^ " @yack_string_concat(" ^ LlvmTypes.stringTy ^ " %left, " ^ LlvmTypes.stringTy ^ " %right) {")
        , "entry:"
        , ("  %ldata = extractvalue " ^ LlvmTypes.stringTy ^ " %left, 0")
        , ("  %llen = extractvalue " ^ LlvmTypes.stringTy ^ " %left, 1")
        , ("  %lowned = extractvalue " ^ LlvmTypes.stringTy ^ " %left, 2")
        , ("  %rdata = extractvalue " ^ LlvmTypes.stringTy ^ " %right, 0")
        , ("  %rlen = extractvalue " ^ LlvmTypes.stringTy ^ " %right, 1")
        , ("  %rowned = extractvalue " ^ LlvmTypes.stringTy ^ " %right, 2")
        , "  %total = add i64 %llen, %rlen"
        , "  %size = add i64 %total, 1"
        , "  %mem = call ptr @yack_string_alloc(i64 %size)"
        , "  call ptr @memcpy(ptr %mem, ptr %ldata, i64 %llen)"
        , "  %offset = getelementptr i8, ptr %mem, i64 %llen"
        , "  call ptr @memcpy(ptr %offset, ptr %rdata, i64 %rlen)"
        , "  %end = getelementptr i8, ptr %mem, i64 %total"
        , "  store i8 0, ptr %end"
        , "  br i1 %lowned, label %freeleft, label %afterleft"
        , "freeleft:"
        , "  call void @yack_free(ptr %ldata)"
        , "  br label %afterleft"
        , "afterleft:"
        , "  br i1 %rowned, label %freeright, label %afterright"
        , "freeright:"
        , "  call void @yack_free(ptr %rdata)"
        , "  br label %afterright"
        , "afterright:"
        , ("  %v0 = insertvalue " ^ LlvmTypes.stringTy ^ " undef, ptr %mem, 0")
        , ("  %v1 = insertvalue " ^ LlvmTypes.stringTy ^ " %v0, i64 %total, 1")
        , ("  %v2 = insertvalue " ^ LlvmTypes.stringTy ^ " %v1, i1 true, 2")
        , ("  ret " ^ LlvmTypes.stringTy ^ " %v2")
        , "}"
        , ""
        ]

      val generated = List.rev (!lines)

      val calledSymbols = !(#calledSymbols cx)

      fun isCalled declaration =
        List.exists
          (fn symbol => symbol = #symbol (declaration : Ir.externDecl))
          calledSymbols
      val nativeDepsRev =
        List.foldl
          (fn (declaration, acc) =>
            case #library (declaration : Ir.externDecl) of
              NONE => acc
            | SOME library =>
                if not (isCalled declaration) then acc
                else if List.exists
                        (fn (package, name) =>
                          package = #package declaration andalso name = library)
                        acc
                then acc
                else (#package declaration, library) :: acc)
          [] externs
      val nativeDeps = List.rev nativeDepsRev

      fun fromSymbols needle =
        List.exists (fn symbol => String.isSubstring needle symbol)
          calledSymbols

      val usesScratch = fromSymbols "yack_scratch_enter"

      val usesThreads =
        fromSymbols "yack_thread_spawn" orelse fromSymbols "yack_chan_"

      val allocationRuntime =
        AllocRuntime.runtime (mode, reserve, debugAlloc, usesScratch,
                              usesThreads, Memory.traceEnabled ())
        @ AllocRuntime.budgetRuntime ()

      val profiling = Memory.profileEnabled ()
      val profiledFunctions: Ir.funDef list =
        List.filter (fn ({name, ...} : Ir.funDef) => name <> "") functions
      val profiledCount = List.length profiledFunctions
      fun profileName ({sourceName, ...} : Ir.funDef) =
        if String.isPrefix "$" sourceName then
          String.extract (sourceName, 1, NONE)
        else sourceName
      val profiledIds : (string * int) list =
        List.tabulate
          (profiledCount,
           fn index =>
             (#name (List.nth (profiledFunctions, index)), index))
      fun idFor name =
        case List.find (fn (candidate, _) => candidate = name) profiledIds of
          SOME (_, id) => SOME id
        | NONE => NONE
      val profileTables =
        if not profiling then []
        else
          let
            val count = Int.toString profiledCount
            val nameLines =
              List.tabulate
                (profiledCount,
                 fn index =>
                   "@.prof.name." ^ Int.toString index ^
                   " = private unnamed_addr constant " ^
                   AllocRuntime.constantString
                     (profileName (List.nth (profiledFunctions, index))))
          in
            [ "@yack_prof_names_data = private global [" ^ count ^
              " x ptr] [" ^
              String.concatWith ", "
                (List.tabulate
                   (profiledCount,
                    fn index => "ptr @.prof.name." ^ Int.toString index)) ^ "]" ]
            @ nameLines
          end

      fun instrument (lines : string list) : string list =
        let
          val current = ref (NONE : int option)
          val pending = ref (NONE : int option)
          val output = ref ([] : string list)
          fun emit text = output := text :: !output
          fun nameOfDefine line =
            let
              val size = String.size line
              fun findAt i =
                if i >= size then size
                else if String.sub (line, i) = #"@" then i + 1
                else findAt (i + 1)
              val start = findAt 0
              fun stopAt i =
                if i >= size orelse String.sub (line, i) = #"(" then i
                else stopAt (i + 1)
              val stop = stopAt start
            in
              if start >= size then ""
              else String.substring (line, start, stop - start)
            end
          fun isLabel line =
            let val size = String.size line in
              size > 1 andalso String.sub (line, size - 1) = #":"
            end

          fun isRet line =
            String.isPrefix "ret " line orelse String.isPrefix "  ret " line
          fun enterText id =
            "  call void @yack_prof_enter(i32 " ^ Int.toString id ^ ")"
          fun exitText id =
            "  call void @yack_prof_exit(i32 " ^ Int.toString id ^ ")"
          fun step line =
            if String.isPrefix "define " line then
              ( current := idFor (nameOfDefine line)
              ; pending := !current
              ; emit line
              )
            else if String.isPrefix "}" line then
              ( current := NONE ; pending := NONE ; emit line )
            else
              case !pending of
                SOME id =>
                  if isLabel line then
                    ( pending := NONE
                    ; emit line
                    ; emit (enterText id)
                    )
                  else emit line
              | NONE =>
                  (case !current of
                     SOME id => if isRet line then (emit (exitText id); emit line)
                                else emit line
                   | NONE => emit line)
          val _ = List.app step lines
        in
          List.rev (!output)
        end

      val fixedDeclarations : (string option * string) list =
        [ (NONE, "")
        , (NONE, "@.fmt_int = private unnamed_addr constant [4 x i8] c\"%d\\0A\\00\"")
        , (NONE, "@.fmt_float = private unnamed_addr constant [4 x i8] c\"%f\\0A\\00\"")
        , (NONE, "@.fmt_float_g15 = private unnamed_addr constant [6 x i8] c\"%.15g\\00\"")
        , (NONE, "@.fmt_float_g16 = private unnamed_addr constant [6 x i8] c\"%.16g\\00\"")
        , (NONE, "@.fmt_float_g17 = private unnamed_addr constant [6 x i8] c\"%.17g\\00\"")
        , (NONE, "@.fmt_string = private unnamed_addr constant [6 x i8] c\"%.*s\\0A\\00\"")
        , (NONE, "@.fmt_span = private unnamed_addr constant [5 x i8] c\"%.*s\\00\"")
        , (NONE, "@.fmt_int64 = private unnamed_addr constant [6 x i8] c\"%lld\\0A\\00\"")
        , (NONE, "@.mode_rbe = private unnamed_addr constant [4 x i8] c\"rbe\\00\"")
        , (NONE, "@.mode_wbe = private unnamed_addr constant [4 x i8] c\"wbe\\00\"")
        , (NONE, "@stdin = external global ptr")
        , (NONE, "@yack_fmt_buffer = thread_local global [64 x i8] zeroinitializer")
        , (SOME "printf", "declare i32 @printf(ptr, ...) #1")
        , (SOME "abort", "declare void @abort() noreturn")
        , (SOME "memcpy", "declare ptr @memcpy(ptr, ptr, i64) #1")
        , (SOME "madvise", "declare i32 @madvise(ptr, i64, i32) #1")
        , (SOME "memcmp", "declare i32 @memcmp(ptr, ptr, i64) #0")
        , (SOME "memchr", "declare ptr @memchr(ptr, i32, i64) #0")
        , (SOME "snprintf", "declare i32 @snprintf(ptr, i64, ptr, ...) #1")
        , (SOME "strlen", "declare i64 @strlen(ptr) #0")
        , (SOME "strtoll", "declare i64 @strtoll(ptr, ptr, i32) #1")
        , (SOME "strtod", "declare double @strtod(ptr, ptr) #1")
        , (SOME "fopen", "declare ptr @fopen(ptr, ptr) #1")
        , (SOME "fclose", "declare i32 @fclose(ptr) #1")
        , (SOME "fseek", "declare i32 @fseek(ptr, i64, i32) #1")
        , (SOME "ftell", "declare i64 @ftell(ptr) #1")
        , (SOME "fread", "declare i64 @fread(ptr, i64, i64, ptr) #1")
        , (SOME "fwrite", "declare i64 @fwrite(ptr, i64, i64, ptr) #1")
        , (SOME "recv", "declare i64 @recv(i32, ptr, i64, i32) #1")
        , (SOME "send", "declare i64 @send(i32, ptr, i64, i32) #1")
        , (SOME "writev", "declare i64 @writev(i32, ptr, i32) #1")
        , (SOME "socket", "declare i32 @socket(i32, i32, i32) #1")
        , (SOME "bind", "declare i32 @bind(i32, ptr, i32) #1")
        , (SOME "setsockopt", "declare i32 @setsockopt(i32, i32, i32, ptr, i32) #1")
        , (SOME "listen", "declare i32 @listen(i32, i32) #1")
        , (SOME "accept", "declare i32 @accept(i32, ptr, ptr) #1")
        , (SOME "accept4", "declare i32 @accept4(i32, ptr, ptr, i32) #1")
        , (SOME "connect", "declare i32 @connect(i32, ptr, i32) #1")
        , (SOME "getsockname", "declare i32 @getsockname(i32, ptr, ptr) #1")
        , (SOME "close", "declare i32 @close(i32) #1")

        , (SOME "read", "declare i64 @read(i32, ptr, i64) #1")
        , (SOME "write", "declare i64 @write(i32, ptr, i64) #1")
        , (SOME "exit", "declare void @exit(i32) noreturn")
        , (SOME "fcntl", "declare i32 @fcntl(i32, i32, i32) #1")
        , (SOME "epoll_create1", "declare i32 @epoll_create1(i32) #1")
        , (SOME "epoll_ctl", "declare i32 @epoll_ctl(i32, i32, i32, ptr) #1")
        , (SOME "epoll_wait", "declare i32 @epoll_wait(i32, ptr, i32, i32) #1")
        , (SOME "htons", "declare i16 @htons(i16) #1")
        , (SOME "htonl", "declare i32 @htonl(i32) #1")
        , (SOME "ntohs", "declare i16 @ntohs(i16) #1")
        , (SOME "__errno_location", "declare ptr @__errno_location() #1")
        , (NONE, "@yack_empty = private unnamed_addr constant [1 x i8] zeroinitializer")
        , (NONE, "")
        ]
      val fixedDeclarationLines =
        List.map (fn (_, line) => line) fixedDeclarations

      val declaredSymbols =
        List.mapPartial (fn (symbol, _) => symbol) fixedDeclarations
      fun isDeclared symbol =
        List.exists (fn candidate => candidate = symbol) declaredSymbols
      val externDeclarations =
        List.filter
          (fn (declaration : Ir.externDecl) =>
            not (isDeclared (#symbol declaration)))
          externs
      val externLines =
        List.map
          (fn {symbol, parameters, result, ...} =>
            let
              fun cParameter ty =
                case ty of
                  Ir.TString => "ptr"
                | Ir.TBorrow (Ir.TString, _) => "ptr"
                | _ => abiParameterTy ty
              val resultText =
                if isUnit result then "void" else abiResultTy result
            in
              "declare " ^ resultText ^ " @" ^ symbol ^ "(" ^
              String.concatWith ", " (List.map cParameter parameters) ^ ")"
            end)
          externDeclarations

      val preamble =
        dataDeclarations @ nullaryDeclarations @ stringDeclarations @
        closureDeclarations @
        fixedDeclarationLines @ externLines @
        [ ""
        , "attributes #0 = { nounwind readonly willreturn }"
        , "attributes #1 = { nounwind willreturn }"
        , "attributes #2 = { nounwind allocsize(0) willreturn }"
        , ""
        ] @ allocationRuntime @ stringRuntime @ AllocRuntime.parseRuntime ()
          @ (if profiling then
               profileTables @ AllocRuntime.profileRuntime profiledCount
             else [])

      val mainWrapper =
        case findMain () of
          NONE => []
        | SOME {name, ...} =>
            if stackMode then
              [ "define i32 @main() {"
              , "entry:" ]
              @ (if profiling then [ "  call void @yack_profile_start()" ] else [])
              @
              [ "  call void @yack_root_init()"
              , "  call void @yack_region_init(ptr @yack_main_region, ptr @yack_root_region)"
              , "  call void @" ^ name ^
                "(ptr @yack_main_region, ptr @yack_root_region)"
              , "  ret i32 0"
              , "}"
              ]
            else
              [ "define i32 @main() {"
              , "entry:" ]
              @ (if profiling then [ "  call void @yack_profile_start()" ] else [])
              @
              [ "  call void @" ^ name ^ "()"
              ]
              @ (if debugAlloc then
                   [ "  call void @yack_alloc_report()" ]
                 else [])
              @ [ "  ret i32 0"
                , "}"
                ]
    in
      let

        fun addSanitize line =
          if String.isPrefix "define " line then
            let val size = String.size line in
              if size >= 2 andalso
                 String.substring (line, size - 2, 2) = " {"
              then String.substring (line, 0, size - 2) ^ " #3 {"
              else line
            end
          else line

        fun applyLinkage line =
          if not (String.isPrefix "define " line) then line
          else
            let
              fun indexOf (text, wanted) =
                let
                  val size = String.size text
                  fun loop i =
                    if i >= size then NONE
                    else if String.sub (text, i) = wanted then SOME i
                    else loop (i + 1)
                in
                  loop 0
                end
              val rest = String.extract (line, 7, NONE)
              val name =
                case indexOf (rest, #"@") of
                  NONE => ""
                | SOME at =>
                    let val afterAt = String.extract (rest, at + 1, NONE) in
                      case indexOf (afterAt, #"(") of
                        NONE => afterAt
                      | SOME par => String.extract (afterAt, 0, SOME par)
                    end
              val tokens = String.tokens (fn c => c = #" ") rest
              val firstWord = case tokens of word :: _ => word | [] => ""
              val hasLinkage =
                firstWord = "internal" orelse firstWord = "private" orelse
                firstWord = "available_externally" orelse
                firstWord = "external" orelse
                String.isPrefix "linkonce" firstWord orelse
                String.isPrefix "weak" firstWord
              val rest =
                if name = "main" orelse hasLinkage then rest
                else "internal " ^ rest
              val size = String.size rest
              val rest =
                if size >= 2 andalso
                   String.substring (rest, size - 2, 2) = " {" then
                  let
                    val head = String.substring (rest, 0, size - 2)
                    val hasNounwind =
                      List.exists
                        (fn word => word = "nounwind")
                        (String.tokens (fn c => c = #" ") head)
                  in
                    if hasNounwind then head ^ " {" else head ^ " nounwind {"
                  end
                else rest
            in
              "define " ^ rest
            end
        val body =
          preamble @ generated @ [""] @ mainWrapper @ [""]
        val body = List.map applyLinkage body
        val body = if profiling then instrument body else body
        val body =
          if Memory.poisonEnabled () then
            List.map addSanitize body @
            [ "attributes #3 = { sanitize_address }"
            , ""
            ]
          else body
      in
        (String.concatWith "\n" body, nativeDeps)
      end
    end
end
