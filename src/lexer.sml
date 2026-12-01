structure Lexer =
struct
  type result =
    { tokens : Token.t list
    , diagnostics : Diag.t list
    , comments : (Diag.span * string) list
    }

  fun isKeyword text =
    case text of
      "fun" => true
    | "rec" => true
    | "val" => true
    | "let" => true
    | "arena" => true
    | "in" => true
    | "end" => true
    | "if" => true
    | "then" => true
    | "else" => true
    | "true" => true
    | "false" => true
    | "fn" => true
    | "type" => true
    | "datatype" => true
    | "case" => true
    | "of" => true
    | "borrow" => true
    | "guard" => true
    | "mut" => true
    | "from" => true
    | "andalso" => true
    | "orelse" => true

    | "land" => true
    | "lor" => true
    | "lxor" => true
    | "lsl" => true
    | "lsr" => true
    | "asr" => true
    | _ => false

  fun isPunct2 text =
    case text of
      "<=" => true
    | ">=" => true
    | "<>" => true
    | "=>" => true
    | "->" => true
    | "<-" => true
    | "|>" => true
    | "&&" => true
    | "||" => true
    | "::" => true
    | "<<" => true
    | ">>" => true
    | _ => false

  fun isPunct1 text =
    String.size text = 1 andalso
    (case String.sub (text, 0) of
       #"(" => true
     | #")" => true
     | #"[" => true
     | #"]" => true
     | #"," => true
     | #"=" => true
     | #"+" => true
     | #"-" => true
     | #"*" => true
     | #"/" => true
     | #"%" => true
     | #"^" => true
     | #"<" => true
     | #">" => true
     | #":" => true
     | #";" => true
     | #"{" => true
     | #"}" => true
     | #"." => true
     | #"|" => true
     | #"&" => true
     | #"!" => true
     | #"@" => true
     | #"?" => true
     | _ => false)

  fun isOperatorChar ch =
    case ch of
      #"!" => true | #"$" => true | #"%" => true | #"&" => true
    | #"*" => true | #"+" => true | #"-" => true | #"/" => true
    | #":" => true | #"<" => true | #"=" => true | #">" => true
    | #"?" => true | #"@" => true | #"^" => true | #"|" => true
    | #"~" => true
    | _ => false

  fun isReservedOperator text =
    case text of
      "=" => true | "<>" => true | "<" => true | "<=" => true
    | ">" => true | ">=" => true | "+" => true | "-" => true
    | "*" => true | "/" => true | "%" => true | "^" => true
    | "::" => true | "|>" => true | "->" => true | "=>" => true
    | "<-" => true | "<<" => true | ">>" => true | "|" => true
    | "&" => true | "!" => true | "?" => true | "@" => true
    | ":" => true | ";" => true | "||" => true | "&&" => true

    | "<<>>" => true
    | _ => false

  fun isUserOperator text =
    String.size text >= 2 andalso
    (case String.sub (text, 0) of
       #"&" => false
     | #"!" => false
     | #"?" => false
     | _ => true) andalso
    not (isReservedOperator text)

  fun lex source = lexIn (0, source)

  and lexIn (fileId, source) =
    let
      val size = String.size source
      val comments = ref []

      fun charAt i = String.sub (source, i)

      fun isSpace ch =
        ch = #" " orelse ch = #"\t" orelse ch = #"\r" orelse ch = #"\n"

      fun isLetter ch = Char.isAlpha ch orelse ch = #"_"

      fun isIdentChar ch =
        Char.isAlphaNum ch orelse ch = #"_" orelse ch = #"'"

      fun mkPos (_, line, column, offset) =
        {file = fileId, line = line, column = column, offset = offset,
         synthetic = 0}

      fun mkSpan (_, l1, c1, o1) (_, l2, c2, o2) =
        { start = {file = fileId, line = l1, column = c1, offset = o1,
                   synthetic = 0}
        , stop = {file = fileId, line = l2, column = c2, offset = o2,
                  synthetic = 0}
        }

      fun step (i, line, column, offset) =
        if i >= size then (i, line, column, offset)
        else if charAt i = #"\n" then (i + 1, line + 1, 1, offset + 1)
        else (i + 1, line, column + 1, offset + 1)

      fun scan (state as (i, _, _, _), tokens, diagnostics) =
        if i >= size then
          let
            val point = mkPos state
            val eof = {kind = Token.Eof, span = {start = point, stop = point}}
          in
            { tokens = List.rev (eof :: tokens)
            , diagnostics = List.rev diagnostics
            , comments = List.rev (!comments)
            }
          end
        else
          let
            val ch = charAt i
          in
            if isSpace ch then
              scan (step state, tokens, diagnostics)

            else if ch = #"(" andalso i + 1 < size andalso charAt (i + 1) = #"*" then
              let
                val start = state
                val (_, _, _, startOffset) = start

                val hints =
                  let
                    fun run k =
                      if k < size andalso isOperatorChar (charAt k)
                      then run (k + 1)
                      else k

                    val stop = run (startOffset + 1)
                  in
                    if stop >= startOffset + 3 andalso stop < size
                       andalso charAt stop = #")"
                    then
                      let
                        val operator =
                          String.substring
                            (source, startOffset + 1, stop - startOffset - 1)
                      in
                        ["to name an operator that starts with `*`, write `( " ^
                         operator ^ " )`"]
                      end
                    else ["close the comment with `*)`"]
                  end

                fun skip (state', depth) =
                  let val (j, _, _, _) = state' in
                    if j >= size then
                      let
                        val diagnostic =
                          Diag.error
                            ( "E2001"
                            , "unterminated comment"
                            , mkSpan start state'
                            , []
                            , hints
                            )
                      in
                        (state', diagnostic :: diagnostics)
                      end
                    else if charAt j = #"("
                         andalso j + 1 < size
                         andalso charAt (j + 1) = #"*"
                    then
                      skip (step (step state'), depth + 1)
                    else if charAt j = #"*"
                         andalso j + 1 < size
                         andalso charAt (j + 1) = #")"
                    then
                      if depth = 1
                      then (step (step state'), diagnostics)
                      else skip (step (step state'), depth - 1)
                    else
                      skip (step state', depth)
                  end

                val (state', diagnostics') =
                  skip (step (step state), 1)
                val (_, _, _, startOffset) = state
                val (_, _, _, stopOffset) = state'
                val text =
                  String.substring (source, startOffset, stopOffset - startOffset)
                val _ =
                  comments := (mkSpan state state', text) :: !comments
              in
                scan (state', tokens, diagnostics')
              end

            else if ch = #"[" andalso i + 1 < size andalso
                    (charAt (i + 1) = #"%" orelse charAt (i + 1) = #"@") then
              let
                val isAttribute = charAt (i + 1) = #"@"
                val hasAtAt =
                  i + 2 < size andalso charAt (i + 2) = #"@"
                val validPrefix = not isAttribute orelse hasAtAt
                val afterOpen =
                  if isAttribute andalso hasAtAt
                  then step (step (step state))
                  else step (step state)
                val (_, _, _, nameOffset) = afterOpen

                fun isNameChar c =
                  Char.isAlphaNum c orelse c = #"_" orelse c = #"'" orelse
                  c = #"."
                fun takeName state' =
                  let val (j, _, _, _) = state' in
                    if j < size andalso isNameChar (charAt j)
                    then takeName (step state') else state'
                  end
                val nameEnd = takeName afterOpen
                val (nameStop, _, _, _) = nameEnd
                val name =
                  String.substring (source, nameOffset, nameStop - nameOffset)

                fun trim text =
                  let
                    val length = String.size text
                    fun left index =
                      if index < length andalso
                         Char.isSpace (String.sub (text, index))
                      then left (index + 1) else index
                    fun right index =
                      if index >= 0 andalso
                         Char.isSpace (String.sub (text, index))
                      then right (index - 1) else index
                    val first = left 0
                    val last = right (length - 1)
                  in
                    if last < first then ""
                    else String.substring (text, first, last - first + 1)
                  end

                fun skipString (state', acc) =
                  let val (j, _, _, _) = state' in
                    if j >= size then (state', acc, false)
                    else if charAt j = #"\\" andalso j + 1 < size then
                      skipString
                        (step (step state'), charAt (j + 1) :: charAt j :: acc)
                    else if charAt j = #"\"" then
                      (step state', charAt j :: acc, true)
                    else skipString (step state', charAt j :: acc)
                  end

                and skipComment (state', depth, acc) =
                  let val (j, _, _, _) = state' in
                    if j >= size then (state', acc, false)
                    else if charAt j = #"(" andalso j + 1 < size
                          andalso charAt (j + 1) = #"*" then
                      skipComment
                        ( step (step state'), depth + 1
                        , charAt (j + 1) :: charAt j :: acc
                        )
                    else if charAt j = #"*" andalso j + 1 < size
                          andalso charAt (j + 1) = #")" then
                      if depth = 1 then
                        (step (step state'), charAt (j + 1) :: charAt j :: acc,
                         true)
                      else
                        skipComment
                          ( step (step state'), depth - 1
                          , charAt (j + 1) :: charAt j :: acc
                          )
                    else
                      skipComment (step state', depth, charAt j :: acc)
                  end

                fun nameEndToEof state' =
                  let val (j, _, _, _) = state' in
                    if j >= size then state' else nameEndToEof (step state')
                  end

                and scanPayload (state', depth, acc) =
                  let val (j, _, _, _) = state' in
                    if j >= size then NONE
                    else if charAt j = #"\"" then
                      let
                        val (after, acc', closed) =
                          skipString (step state', charAt j :: acc)
                      in
                        if closed then scanPayload (after, depth, acc')
                        else NONE
                      end
                    else if charAt j = #"(" andalso j + 1 < size
                          andalso charAt (j + 1) = #"*" then
                      let
                        val (after, acc', closed) =
                          skipComment
                            (step (step state'), 1,
                             charAt (j + 1) :: charAt j :: acc)
                      in
                        if closed then scanPayload (after, depth, acc')
                        else NONE
                      end
                    else if charAt j = #"[" then
                      scanPayload (step state', depth + 1, charAt j :: acc)
                    else if charAt j = #"]" then
                      if depth = 1 then
                        SOME (step state', String.implode (List.rev acc))
                      else
                        scanPayload (step state', depth - 1, charAt j :: acc)
                    else
                      scanPayload (step state', depth, charAt j :: acc)
                  end

                val malformed = not validPrefix orelse name = ""
              in
                if malformed then
                  let
                    val diagnostic =
                      Diag.error
                        ( "E2002"
                        , "expected `[@@name payload]`"
                        , mkSpan state (step state)
                        , []
                        , ["write `[@@deriving eq, show]`"]
                        )
                  in
                    scan (step state, tokens, diagnostic :: diagnostics)
                  end
                else
                  case scanPayload (nameEnd, 1, []) of
                    NONE =>
                      let
                        val diagnostic =
                          Diag.error
                            ( "E2001"
                            , "unterminated extension"
                            , mkSpan state (nameEndToEof nameEnd)
                            , []
                            , ["close it with `]`"]
                            )
                      in
                        (scan (nameEndToEof nameEnd, tokens,
                               diagnostic :: diagnostics))
                      end
                    | SOME (afterClose, raw) =>
                        let
                          val payload = trim raw
                          val kind =
                            if isAttribute then Token.ExtAttr (name, payload)
                            else Token.ExtPoint (name, payload)
                        in
                          scan ( afterClose
                               , {kind = kind, span = mkSpan state afterClose}
                                 :: tokens
                               , diagnostics
                               )
                        end
              end

            else if ch = #"\"" then
              let
                val start = state

                fun unterminatedInterp (dollarState, state', diagnostics) =
                  Diag.error
                    ( "E2001"
                    , "unterminated interpolation"
                    , mkSpan dollarState state'
                    , []
                    , ["close it with `}`"]
                    ) :: diagnostics

                fun scanNestedString (state', acc, diagnostics, dollarState) =
                  let val (j, _, _, _) = state' in
                    if j >= size orelse charAt j = #"\n" then
                      (state', acc,
                       unterminatedInterp (dollarState, state', diagnostics))
                    else if charAt j = #"\"" then
                      (step state', charAt j :: acc, diagnostics)
                    else if charAt j = #"\\" then
                      let
                        val afterSlash = step state'
                        val (k, _, _, _) = afterSlash
                      in
                        if k >= size then
                          ( afterSlash, charAt j :: acc
                          , unterminatedInterp
                              (dollarState, afterSlash, diagnostics)
                          )
                        else
                          ( step afterSlash
                          , charAt k :: charAt j :: acc
                          , diagnostics
                          )
                      end
                    else if charAt j = #"$" andalso j + 1 < size
                          andalso charAt (j + 1) = #"{" then
                      let
                        val nested = step (step state')
                        val diagnostic =
                          Diag.error
                            ( "E2013"
                            , "nested interpolation"
                            , mkSpan state' nested
                            , ["an interpolated string cannot contain another one"]
                            , ["write the inner value with `sprintf` instead"]
                            )
                      in
                        scanNestedString
                          ( nested, #"{" :: #"$" :: acc
                          , diagnostic :: diagnostics, dollarState
                          )
                      end
                    else
                      scanNestedString
                        (step state', charAt j :: acc, diagnostics, dollarState)
                  end

                and scanInterp (state', depth, acc, diagnostics, dollarState) =
                  let val (j, _, _, _) = state' in
                    if j >= size orelse charAt j = #"\n" then
                      ( state', String.implode (List.rev acc)
                      , unterminatedInterp (dollarState, state', diagnostics)
                      )
                    else if charAt j = #"\"" then
                      let
                        val (after, acc', diagnostics') =
                          scanNestedString
                            (step state', charAt j :: acc, diagnostics,
                             dollarState)
                      in
                        scanInterp
                          (after, depth, acc', diagnostics', dollarState)
                      end
                    else if charAt j = #"{" then
                      scanInterp
                        ( step state', depth + 1, charAt j :: acc
                        , diagnostics, dollarState
                        )
                    else if charAt j = #"}" then
                      if depth = 1 then
                        (step state', String.implode (List.rev acc), diagnostics)
                      else
                        scanInterp
                          ( step state', depth - 1, charAt j :: acc
                          , diagnostics, dollarState
                          )
                    else
                      scanInterp
                        ( step state', depth, charAt j :: acc
                        , diagnostics, dollarState
                        )
                  end

                fun scanString (state', acc, rawAcc, pieces, diagnostics) =
                  let val (j, _, _, _) = state' in
                    if j >= size then
                      let
                        val diagnostic =
                          Diag.error
                            ( "E2001"
                            , "unterminated string literal"
                            , mkSpan start state'
                            , []
                            , ["close the string with `\"`"]
                            )
                      in
                        (state', String.implode (List.rev acc), rawAcc, pieces,
                         diagnostic :: diagnostics)
                      end
                    else if charAt j = #"\"" then
                      (step state', String.implode (List.rev acc), rawAcc,
                       pieces, diagnostics)
                    else if charAt j = #"$" andalso j + 1 < size
                          andalso charAt (j + 1) = #"{" then
                      let
                        val codeStart = step (step state')
                        val (_, _, _, codeOffset) = codeStart
                        val (afterCode, code, diagnostics') =
                          scanInterp (codeStart, 1, [], diagnostics, state')
                        val flushed =
                          case rev rawAcc of
                            [] => pieces
                          | raw => Token.PText (String.implode raw) :: pieces
                        val pieces' =
                          Token.PCode (code, codeOffset) :: flushed
                      in
                        scanString (afterCode, [], [], pieces', diagnostics')
                      end
                    else if charAt j = #"\\" then
                      let
                        val afterSlash = step state'
                        val (k, _, _, _) = afterSlash
                      in
                        if k >= size then
                          let
                            val diagnostic =
                              Diag.error
                                ( "E2001"
                                , "unterminated escape sequence"
                                , mkSpan start afterSlash
                                , []
                                , []
                                )
                          in
                            ( afterSlash, String.implode (List.rev acc)
                            , charAt j :: rawAcc, pieces, diagnostic :: diagnostics
                            )
                          end
                        else
                          let
                            val escaped = charAt k
                            val afterEscape = step afterSlash
                            val (decoded, diagnostics') =
                              case escaped of
                                #"n" => (#"\n", diagnostics)
                              | #"t" => (#"\t", diagnostics)
                              | #"r" => (#"\r", diagnostics)
                              | #"\\" => (#"\\", diagnostics)
                              | #"\"" => (#"\"", diagnostics)
                              | #"$" => (#"$", diagnostics)
                              | #"0" => (#"\000", diagnostics)
                              | _ =>
                                  ( escaped
                                  , Diag.error
                                      ( "E2001"
                                      , "unknown string escape `\\" ^
                                        Char.toString escaped ^ "`"
                                      , mkSpan afterSlash afterEscape
                                      , []
                                      , ["use \\n, \\t, \\r, \\\\, \\\", \\$ or \\0"]
                                      ) :: diagnostics
                                  )
                          in
                            scanString
                              ( afterEscape, decoded :: acc
                              , escaped :: charAt j :: rawAcc
                              , pieces, diagnostics'
                              )
                          end
                      end
                    else
                      scanString
                        ( step state', charAt j :: acc
                        , charAt j :: rawAcc, pieces, diagnostics
                        )
                  end
                val (state', text, rawAcc, pieces, diagnostics') =
                  scanString (step state, [], [], [], diagnostics)
                val pieces' =
                  case rev rawAcc of
                    [] => pieces
                  | raw => Token.PText (String.implode raw) :: pieces
                val hasCode =
                  List.exists (fn Token.PCode _ => true | _ => false) pieces'
                val token =
                  if hasCode then
                    { kind = Token.InterpString (List.rev pieces')
                    , span = mkSpan start state'
                    }
                  else
                    { kind = Token.StringLit text
                    , span = mkSpan start state'
                    }
              in
                scan (state', token :: tokens, diagnostics')
              end

            else if Char.isDigit ch then
              let
                fun takeDigits state' =
                  let val (j, _, _, _) = state' in
                    if j < size andalso Char.isDigit (charAt j)
                    then takeDigits (step state')
                    else state'
                  end

                fun takeExponent state' =
                  let val (j, _, _, _) = state' in
                    if j < size andalso
                       (charAt j = #"e" orelse charAt j = #"E") then
                      let
                        val afterE = step state'
                        val (j1, _, _, _) = afterE
                        val afterSign =
                          if j1 < size andalso
                             (charAt j1 = #"+" orelse charAt j1 = #"-")
                          then step afterE
                          else afterE
                        val (j2, _, _, _) = afterSign
                      in
                        if j2 < size andalso Char.isDigit (charAt j2)
                        then takeDigits afterSign
                        else state'
                      end
                    else state'
                  end
                val afterInteger = takeDigits (step state)
                val (integerEnd, _, _, _) = afterInteger
                val hasFraction =
                  integerEnd + 1 < size andalso
                  charAt integerEnd = #"." andalso
                  Char.isDigit (charAt (integerEnd + 1))
                val (state', isFloat) =
                  if hasFraction then
                    let
                      val afterDot = step afterInteger
                      val afterFraction = takeDigits afterDot
                      val afterExponent = takeExponent afterFraction
                    in
                      (afterExponent, true)
                    end
                  else
                    let val afterExponent = takeExponent afterInteger
                    in
                      (afterExponent, afterExponent <> afterInteger)
                    end
                val (j, _, _, _) = state'
                val text = String.substring (source, i, j - i)
                val token =
                  { kind =
                      if isFloat then Token.FloatLit text
                      else Token.IntLit text
                  , span = mkSpan state state'
                  }
              in
                scan (state', token :: tokens, diagnostics)
              end

            else if ch = #"'" then
              let
                val equality =
                  i + 1 < size andalso charAt (i + 1) = #"'"
                val nameIndex = if equality then i + 2 else i + 1
                fun advanceBy (state', count) =
                  if count <= 0 then state'
                  else advanceBy (step state', count - 1)
                val nameStart = advanceBy (state, if equality then 2 else 1)
                fun takeName state' =
                  let val (j, _, _, _) = state' in
                    if j < size andalso isIdentChar (charAt j)
                    then takeName (step state')
                    else state'
                  end
                val state' = takeName nameStart
                val (j, _, _, _) = state'
              in
                if nameIndex < size andalso isLetter (charAt nameIndex) then
                  let
                    val text = String.substring (source, nameIndex, j - nameIndex)
                    val token =
                      { kind = Token.TyVar (text, equality)
                      , span = mkSpan state state'
                      }
                  in
                    scan (state', token :: tokens, diagnostics)
                  end
                else
                  let
                    val diagnostic =
                      Diag.error
                        ( "E2001"
                        , "expected a type variable name after `'`"
                        , mkSpan state state'
                        , []
                        , []
                        )
                  in
                    scan (state', tokens, diagnostic :: diagnostics)
                  end
              end

            else if ch = #"#" then
              let
                val nameIndex = i + 1
                fun takeName state' =
                  let val (j, _, _, _) = state' in
                    if j < size andalso isIdentChar (charAt j)
                    then takeName (step state')
                    else state'
                  end
                val state' = takeName (step state)
                val (j, _, _, _) = state'
              in
                if nameIndex < size andalso Char.isLower (charAt nameIndex) then
                  let
                    val text =
                      String.substring (source, nameIndex, j - nameIndex)
                    val token =
                      { kind = Token.NatVar text
                      , span = mkSpan state state'
                      }
                  in
                    scan (state', token :: tokens, diagnostics)
                  end
                else
                  let
                    val diagnostic =
                      Diag.error
                        ( "E2001"
                        , "expected a natural parameter name after `#`"
                        , mkSpan state state'
                        , []
                        , []
                        )
                  in
                    scan (state', tokens, diagnostic :: diagnostics)
                  end
              end

            else if isLetter ch then
              let
                fun takeIdent state' =
                  let val (j, _, _, _) = state' in
                    if j < size andalso isIdentChar (charAt j)
                    then takeIdent (step state')
                    else state'
                  end

                val state' = takeIdent (step state)
                val (j, _, _, _) = state'
                val text = String.substring (source, i, j - i)
                val kind =
                  if isKeyword text
                  then Token.Keyword text
                  else Token.Ident text
                val token = {kind = kind, span = mkSpan state state'}
              in
                scan (state', token :: tokens, diagnostics)
              end

            else
              let
                val two =
                  if i + 1 < size
                  then String.substring (source, i, 2)
                  else ""
                val one = String.str ch

                val opEnd =
                  let
                    fun take j =
                      if j < size andalso isOperatorChar (charAt j)
                      then take (j + 1)
                      else j
                  in
                    take i
                  end
                val opText = String.substring (source, i, opEnd - i)
              in

                if two = "?:" then
                  let
                    val state' = step (step state)
                    val token =
                      { kind = Token.TryElse
                      , span = mkSpan state state'
                      }
                  in
                    scan (state', token :: tokens, diagnostics)
                  end
                else if isUserOperator opText then
                  let
                    fun skip (state', 0) = state'
                      | skip (state', n) = skip (step state', n - 1)
                    val state' = skip (state, opEnd - i)
                    val token =
                      { kind = Token.Op opText
                      , span = mkSpan state state'
                      }
                  in
                    scan (state', token :: tokens, diagnostics)
                  end
                else if isPunct2 two then
                  let
                    val state' = step (step state)
                    val token =
                      { kind = Token.Punct two
                      , span = mkSpan state state'
                      }
                  in
                    scan (state', token :: tokens, diagnostics)
                  end
                else if isPunct1 one then
                  let
                    val state' = step state
                    val token =
                      { kind = Token.Punct one
                      , span = mkSpan state state'
                      }
                  in
                    scan (state', token :: tokens, diagnostics)
                  end
                else
                  let
                    val state' = step state
                    val diagnostic =
                      Diag.error
                        ( "E2001"
                        , "unexpected character `" ^ one ^ "`"
                        , mkSpan state state'
                        , []
                        , []
                        )
                  in
                    scan (state', tokens, diagnostic :: diagnostics)
                  end
              end
          end
    in
      scan ((0, 1, 1, 0), [], [])
    end
end
