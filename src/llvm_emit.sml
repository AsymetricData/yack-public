structure LlvmEmit =
struct

  fun intText value =
    if value < Int64.fromInt 0 then "-" ^ Int64.toString (Int64.~ value)
    else Int64.toString value

  fun emitLine (cx : LlvmCtx.t) (line : string) =
    (#lines cx) := line :: !(#lines cx)

  fun hoistAlloca (cx : LlvmCtx.t) (line : string) =
    (#entryAllocas cx) := line :: !(#entryAllocas cx)

  fun flushEntryAllocas (cx : LlvmCtx.t) =
    case !(#entryAllocas cx) of
      [] => ()
    | allocas =>
        let
          val batch = List.rev allocas
          fun insertAfterEntry lines =
            case lines of
              [] => batch
            | current :: rest =>
                if current = "entry:" then
                  batch @ (current :: rest)
                else
                  current :: insertAfterEntry rest
        in
          (#entryAllocas cx) := [];
          (#lines cx) := insertAfterEntry (!(#lines cx))
        end

  fun emit (cx : LlvmCtx.t) (line : string) =
    let
      val lines = #lines cx
      val inEntryBlock = #inEntryBlock cx
      val hasDynamicAlloca = #hasDynamicAlloca cx
    in
      ( lines := line :: !lines
      ; if line = "entry:" then inEntryBlock := true
        else if String.isSuffix ":" line then inEntryBlock := false
        else if String.isPrefix "br " line orelse
                String.isPrefix "ret " line orelse
                String.isPrefix "switch " line orelse
                line = "unreachable" then
          inEntryBlock := false
        else if String.isSubstring " = alloca" line andalso
                not (!inEntryBlock) then
          hasDynamicAlloca := true
        else ()
      )
    end

  fun fresh (cx : LlvmCtx.t) prefix =
    let val index = !(#counter cx)
        val _ = (#counter cx) := index + 1
    in "%" ^ prefix ^ Int.toString index end

  fun freshLabel (cx : LlvmCtx.t) prefix =
    let val index = !(#counter cx)
        val _ = (#counter cx) := index + 1
    in prefix ^ Int.toString index end

  fun hexByte (_ : LlvmCtx.t) value =
    let val digits = "0123456789ABCDEF" in
      String.implode
        [ String.sub (digits, value div 16)
        , String.sub (digits, value mod 16)
        ]
    end

  fun llvmEscape (cx : LlvmCtx.t) text =
    String.concat
      (List.map
         (fn ch =>
           let val code = Char.ord ch in
             if code >= 32 andalso code <= 126 andalso
                ch <> #"\"" andalso ch <> #"\\"
             then Char.toString ch
             else "\\" ^ hexByte cx code
           end)
         (String.explode text))

  fun constantString (cx : LlvmCtx.t) text =
    let
      val escaped = llvmEscape cx text

      val length = Int.toString (String.size text + 1)
    in
      "[" ^ length ^ " x i8] c\"" ^ escaped ^ "\\00\""
    end

  fun registerString (cx : LlvmCtx.t) text =
    let
      val stringLiterals = #stringLiterals cx
    in
      case List.find (fn (_, candidate) => candidate = text) (!stringLiterals) of
        SOME (name, _) => name
      | NONE =>
          let
            val index = !(#stringCounter cx)
            val _ = (#stringCounter cx) := index + 1
            val name = ".str" ^ Int.toString index
            val _ = stringLiterals := (name, text) :: !stringLiterals
          in
            name
          end
    end
end
