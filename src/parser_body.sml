structure ParserBody =
struct
  open ParserState
  open ParserType
  open ParserDecl

fun mkOrPattern patterns =
  case patterns of
    [single] => single
  | first :: _ =>
      Ast.POr
        ( patterns
        , { start = #start (Ast.patternSpan first)
          , stop = #stop (Ast.patternSpan (List.last patterns))
          }
        )
  | [] => raise Fail "internal: empty or-pattern"

fun isBaseTerminator st token =
  !(#stopAtWith st) andalso Token.identOf token = SOME "with"

fun parseFunctionDeclaration st =
  let
    val startToken = current st
    val leadingRec = Token.isKeyword "rec" startToken
    val _ = advance st

    val declaredRec =
      if leadingRec then true
      else if Token.isKeyword "rec" (current st) then (advance st; true)
      else false
    val (name, nameSpan) = parseFunctionName st
    val seen = StringSet.create 16
    fun patternNames pattern =
      case pattern of
        Ast.PVar (paramName, span) => [(paramName, span)]
      | Ast.PWildcard _ => []
      | Ast.PInt _ => []
      | Ast.PBool _ => []
      | Ast.PString (_, rest, _) =>
          (case rest of
             SOME subpattern => patternNames subpattern
           | NONE => [])
      | Ast.PBytes (_, rest, _) =>
          (case rest of
             SOME subpattern => patternNames subpattern
           | NONE => [])
      | Ast.PConstructor (_, argument, _) =>
          (case argument of
             SOME subpattern => patternNames subpattern
           | NONE => [])
      | Ast.PTuple (patterns, _) =>
          List.concat (List.map patternNames patterns)
      | Ast.PRecord (fields, _) =>
          List.concat
            (List.map (fn (_, subpattern) =>
               patternNames subpattern) fields)
      | Ast.POr (alternatives, _) =>
          List.concat (List.map patternNames alternatives)
    fun checkNames pattern =
      List.app
        (fn (paramName, span) =>
          if StringSet.insert (seen, paramName) then ()
          else
            report st
              "E3008"
              ("duplicate parameter `" ^ paramName ^ "`")
              span
              []
              [])
        (patternNames pattern)
    val params =
      if Token.isPunct "(" (current st) then
        let
          val _ = advance st
          fun loop acc =
            let
              val pattern = parsePattern st
              val _ = checkNames pattern
              val annot =
                if Token.isPunct ":" (current st) then
                  (advance st; SOME (parseTy st))
                else NONE
            in
              if Token.isPunct "," (current st) then
                (advance st; loop ((pattern, annot) :: acc))
              else
                (expectPunct st ")"
               ; List.rev ((pattern, annot) :: acc))
            end
        in
          if Token.isPunct ")" (current st) then (advance st; [])
          else loop []
        end
      else
        failAt st
          "E1004"
          ("function declaration requires a parameter list")
          (#span (current st))
          []
          ["write `fun " ^ name ^ " () = ...`; partial application and currying are not supported"]
    val _ =
      if String.isPrefix "(" name andalso List.length params <> 2 then
        report st
          "E2012"
          "an operator function takes exactly two parameters"
          nameSpan
          ["`" ^ name ^ "` has " ^ Int.toString (List.length params)]
          []
      else ()
    val result =
      if Token.isPunct ":" (current st) then (advance st; SOME (parseTy st))
      else NONE
    val _ = expectPunct st "="
    val body = parseExpr st
    val span =
      { start = Token.startOf startToken
      , stop = #stop (Ast.exprSpan body)
      }
  in
    Ast.DFunClause
      { name = name
      , nameSpan = nameSpan
      , params = params
      , result = result
      , recursive = declaredRec
      , body = body
      , span = span
      , attributes = []
      }
  end

and parseFunctionName st =
  let val token = current st in
    case #kind token of
      Token.Punct "(" =>
        (case #kind (peek st 1) of
           Token.Op operator =>
             if Token.isPunct ")" (peek st 2) then
               let
                 val _ = advance st
                 val _ = advance st
                 val close = current st
                 val _ = advance st
                 val span =
                   { start = Token.startOf token
                   , stop = Token.stopOf close
                   }
               in
                 ("(" ^ operator ^ ")", span)
               end
             else
               failAt st
                 "E2002"
                 ("expected `)` after the operator name, found " ^
                  Token.describe (peek st 2))
                 (#span (peek st 2))
                 []
                 []
         | Token.Punct operator =>
             if Lexer.isReservedOperator operator andalso
                Token.isPunct ")" (peek st 2) then
               failAt st
                 "E2012"
                 ("`" ^ operator ^
                  "` is a built-in operator and cannot be redefined")
                 (#span token)
                 []
                 ["declare a new operator with two or more operator \
                  \characters, for example `fun (<+>) (a, b) = ...`"]
             else
               failAt st
                 "E2002"
                 ("expected a function name, found " ^ Token.describe token)
                 (#span token)
                 []
                 []
         | _ =>
             failAt st
               "E2002"
               ("expected a function name, found " ^ Token.describe token)
               (#span token)
               []
               [])
    | _ => expectIdent st "a function name"
  end

and parseExternDeclaration st =
  let
    val startToken = current st
    val _ = advance st
  in
    if Token.isKeyword "type" (current st) then
      parseExternType st startToken
    else
      case Token.identOf (current st) of
        SOME "record" => parseExternRecord st startToken
      | _ => parseExternFunction st startToken
  end

and parseExternType st startToken =
  let
    val _ = expectKeyword st "type"
    val (name, nameSpan) = expectIdent st "an extern type name"
    val span =
      { start = Token.startOf startToken
      , stop = Token.stopOf (previousToken st)
      }
  in
    Ast.DExternType {name = name, nameSpan = nameSpan, span = span}
  end

and parseExternFunction st startToken =
  let
    val _ = expectKeyword st "fun"
    val (name, nameSpan) = expectIdent st "an extern function name"
    val _ = expectPunct st "("
    val params = parseParams st
    val _ =
      List.app
        (fn param =>
          case #annot param of
            SOME _ => ()
          | NONE =>
              report st
                "E2002"
                ("extern parameter `" ^ #name param ^
                 "` needs a type annotation")
                (#span param)
                ["the libc signature cannot be inferred from a body"]
                [ "write `" ^ #name param ^ " : int` or `" ^ #name param ^
                  " : int64`" ])
        params
    val _ = expectPunct st ":"
    val result = parseTy st
    val _ = expectPunct st "="
    val symbolToken = current st
    val symbol =
      case #kind symbolToken of
        Token.StringLit text => (advance st; text)
      | _ =>
          failAt st
            "E2002"
            ("expected the C symbol as a string, found " ^
             Token.describe symbolToken)
            (#span symbolToken)
            []
            ["write `= \"clock_gettime\"`"]
    val _ =
      if validCSymbol symbol then ()
      else
        failAt st
          "E2002"
          ("`" ^ symbol ^ "` is not a C symbol")
          (#span symbolToken)
          []
          ["use letters, digits and underscores, starting with a letter or `_`"]
    val library =
      if Token.isKeyword "from" (current st) then
        let
          val _ = advance st
          val libraryToken = current st
          val text =
            case #kind libraryToken of
              Token.StringLit value => (advance st; value)
            | _ =>
                failAt st
                  "E2002"
                  ("expected the library name as a string after `from`, found " ^
                   Token.describe libraryToken)
                  (#span libraryToken)
                  []
                  ["write `from \"crypto\"`"]
        in
          if validLibraryName text then SOME text
          else
            failAt st
              "E2002"
              ("`" ^ text ^ "` is not a library name")
              (#span libraryToken)
              []
              [ "use letters, digits, `.`, `_`, `+` and `-` only"
              , "write `from \"crypto\"`"
              ]
        end
      else NONE
    val span =
      { start = Token.startOf startToken
      , stop = Token.stopOf (previousToken st)
      }
  in
    Ast.DFun
      { name = name
      , nameSpan = nameSpan
      , params = params
      , result = SOME result
      , recursive = false
      , attributes = []
      , body =
          Ast.EExtern
            { symbol = symbol
            , library = library
            , params = params
            , result = result
            , span = span
            }
      , span = span
      }
  end

and validLibraryName name =
  String.size name > 0 andalso
  List.all
    (fn character =>
      Char.isAlphaNum character orelse
      character = #"." orelse character = #"_" orelse
      character = #"+" orelse character = #"-")
    (String.explode name)

and validCSymbol symbol =
  let
    val size = String.size symbol
    fun isStart ch = Char.isAlpha ch orelse ch = #"_"
    fun isPart ch = Char.isAlphaNum ch orelse ch = #"_"
  in
    size > 0 andalso isStart (String.sub (symbol, 0)) andalso
    List.all (fn index => isPart (String.sub (symbol, index)))
      (List.tabulate (size - 1, fn index => index + 1))
  end

and expectIntLiteral st context =
  let val token = current st in
    case #kind token of
      Token.IntLit text =>
        (case Int.fromString text of
           SOME value => (advance st; value)
         | NONE =>
             failAt st
               "E2002"
               ("invalid integer for " ^ context)
               (#span token)
               []
               [])
    | _ =>
        failAt st
          "E2002"
          ("expected an integer for " ^ context ^ ", found " ^
           Token.describe token)
          (#span token)
          []
          []
  end

and parseExternRecord st startToken =
  let
    val (recordName, _) = expectIdent st "`record`"
    val _ =
      if recordName = "record" then ()
      else
        failAt st
          "E2002"
          ("expected `record`, found `" ^ recordName ^ "`")
          (#span startToken)
          []
          ["write `extern record Name (size = 16) { ... }`"]
    val (name, nameSpan) = expectIdent st "an extern record name"
    val _ = expectPunct st "("
    val (sizeName, _) = expectIdent st "the size field"
    val _ =
      if sizeName = "size" then ()
      else
        failAt st
          "E2002"
          ("expected `size` in an extern record, found `" ^ sizeName ^ "`")
          nameSpan
          []
          ["write `extern record Name (size = 16) { ... }`"]
    val _ = expectPunct st "="
    val size = expectIntLiteral st "the record size"
    val _ =
      if size > 0 then ()
      else
        report st
          "E2002"
          "an extern record needs a positive size"
          nameSpan
          []
          []
    val _ = expectPunct st ")"
    val _ = expectPunct st "{"
    val seen = StringSet.create 16
    fun fields acc =
      if Token.isPunct "}" (current st) then
        let val close = current st
            val _ = advance st
        in (List.rev acc, close) end
      else
        let
          val (field, fieldSpan) = expectIdent st "a field name"
          val _ =
            if StringSet.insert (seen, field) then ()
            else report st "E3013" ("duplicate field `" ^ field ^ "`")
                   fieldSpan [] []
          val _ = expectPunct st ":"
          val ty = parseTy st
          val _ = expectPunct st "@"
          val offset = expectIntLiteral st "a field offset"
          val _ =
            if offset >= 0 then ()
            else report st "E2002" "a field offset cannot be negative"
                   fieldSpan [] []
          val item = (field, ty, offset)
        in
          if Token.isPunct "," (current st) then
            (advance st; fields (item :: acc))
          else
            let val close = current st
                val _ = expectPunct st "}"
            in (List.rev (item :: acc), close) end
        end
    val (fieldList, close) = fields []
    val span =
      { start = Token.startOf startToken
      , stop = Token.stopOf close
      }
  in
    Ast.DExternRecord
      { name = name
      , nameSpan = nameSpan
      , size = size
      , fields = fieldList
      , span = span
      }
  end

and parseParams st =
  if Token.isPunct ")" (current st) then (advance st; [])
  else
    let
      val seen = StringSet.create 256
      fun loop acc =
        let
          val (name, nameSpan) = expectIdent st "a parameter name"
          val (annot, annotStop) =
            if Token.isPunct ":" (current st) then
              let
                val _ = advance st
                val typeToken = current st
                val ty = parseTy st
              in
                (SOME ty, SOME (Token.stopOf typeToken))
              end
            else (NONE, NONE)
          val stop =
            case annotStop of
              SOME position => position
            | NONE => #stop nameSpan
          val span = {start = #start nameSpan, stop = stop}
          val _ =
            if StringSet.insert (seen, name) then ()
            else
              report st
                "E3008"
                ("duplicate parameter `" ^ name ^ "`")
                span
                []
                []
          val param = {name = name, annot = annot, span = span}
        in
          if Token.isPunct "," (current st) then (advance st; loop (param :: acc))
          else (expectPunct st ")"; List.rev (param :: acc))
        end
    in
      loop []
    end

and parseExpr st =
  let
    val left = parsePipe st
  in
    case #kind (current st) of
      Token.TryElse =>
        let
          val elseToken = current st
          val _ = advance st
          val binding =
            case #kind (current st) of
              Token.Ident name =>
                if Token.isPunct "=>" (peek st 1) then
                  (advance st; advance st; SOME name)
                else NONE
            | _ => NONE
          val fallback = parseExpr st
          val span =
            { start = #start (Ast.exprSpan left)
            , stop = Token.stopOf elseToken
            }
        in
          Ast.ETryElse (left, (binding, fallback), span)
        end
    | _ => left
  end

and parseOr st =
  let
    val first = parseAnd st
    fun loop left =
      case infixAt st 1 of
        SOME operator =>
          let
            val _ = advance st
            val right = parseAnd st
            val span =
              { start = #start (Ast.exprSpan left)
              , stop = #stop (Ast.exprSpan right)
              }
          in
            loop (Ast.EBin (operator, left, right, span))
          end
      | NONE => left
  in
    loop first
  end

and parseAnd st =
  let
    val first = parseCompare st
    fun loop left =
      case infixAt st 2 of
        SOME operator =>
          let
            val _ = advance st
            val right = parseCompare st
            val span =
              { start = #start (Ast.exprSpan left)
              , stop = #stop (Ast.exprSpan right)
              }
          in
            loop (Ast.EBin (operator, left, right, span))
          end
      | NONE => left
  in
    loop first
  end

and infixOperatorText token =
  case #kind token of
    Token.Punct operator =>
      if Ast.isBuiltinInfixOperator operator then SOME operator else NONE
  | Token.Op operator => SOME operator
  | Token.Keyword word =>
      if word = "andalso" orelse word = "orelse"
         orelse word = "land" orelse word = "lor" orelse word = "lxor"
         orelse word = "lsl" orelse word = "lsr" orelse word = "asr"
      then SOME word
      else NONE
  | _ => NONE

and infixAt st level =
  case infixOperatorText (current st) of
    SOME operator =>
      let val (operatorLevel, _) = Ast.operatorLevel operator in
        if operatorLevel = level then SOME operator else NONE
      end
  | NONE => NONE

and parsePipe st =
  let
    val first = parseOr st
    fun loop left =
      case infixAt st 0 of
        SOME "|>" =>
        let
          val operatorToken = current st
          val _ = advance st
          val right = parseOr st
          val span =
            { start = #start (Ast.exprSpan left)
            , stop = #stop (Ast.exprSpan right)
            }
          val _ =
            case right of
              Ast.EVar _ => ()
            | Ast.ECall _ => ()
            | Ast.EField _ => ()
            | _ =>
                report st
                  "E2002"
                  ("the right operand of `|>` must be a function call or a function name")
                  (#span operatorToken)
                  []
                  ["write `value |> f (argument)`"]
        in
          loop (Ast.EBin ("|>", left, right, span))
        end
      | SOME operator =>
        let
          val _ = advance st
          val right = parseOr st
          val span =
            { start = #start (Ast.exprSpan left)
            , stop = #stop (Ast.exprSpan right)
            }
        in
          loop (Ast.EBin (operator, left, right, span))
        end
      | NONE => left
  in
    loop first
  end

and parseCompare st =
  let
    val first = parseCons st
    fun loop left =
      case infixAt st 3 of
        SOME operator =>
          let
            val _ = advance st
            val right = parseCons st
            val span =
              { start = #start (Ast.exprSpan left)
              , stop = #stop (Ast.exprSpan right)
              }
          in
            loop (Ast.EBin (operator, left, right, span))
          end
      | NONE => left
  in
    loop first
  end

and parseCons st =
  let
    val first = parseBitor st
  in
    case infixAt st 4 of
      SOME operator =>
        let
          val _ = advance st
          val right = parseCons st
          val span =
            { start = #start (Ast.exprSpan first)
            , stop = #stop (Ast.exprSpan right)
            }
        in
          Ast.EBin (operator, first, right, span)
        end
    | NONE => first
  end

and parseLevelLeft st (level, tighter) =
  let
    val first = tighter st
    fun loop left =
      case infixAt st level of
        SOME operator =>
          let
            val _ = advance st
            val right = tighter st
            val span =
              { start = #start (Ast.exprSpan left)
              , stop = #stop (Ast.exprSpan right)
              }
          in
            loop (Ast.EBin (operator, left, right, span))
          end
      | NONE => left
  in
    loop first
  end

and parseBitor st = parseLevelLeft st (5, parseBitxor)

and parseBitxor st = parseLevelLeft st (6, parseBitand)

and parseBitand st = parseLevelLeft st (7, parseShift)

and parseShift st = parseLevelLeft st (8, parseAdd)

and parseAdd st = parseLevelLeft st (9, parseMul)

and parseMul st = parseLevelLeft st (10, parseUnary)

and parseUnary st =
  let val token = current st in
    if Token.isPunct "-" token then
      let
        val _ = advance st
        val operand = parseUnary st
        val span =
          { start = Token.startOf token
          , stop = #stop (Ast.exprSpan operand)
          }
      in
        Ast.ENeg (operand, span)
      end
    else parsePostfix st
  end

and parsePostfix st =
  let
    fun loop expression =
      if Token.isPunct "?" (current st) then
        let
          val questionToken = current st
          val _ = advance st
          val span =
            { start = #start (Ast.exprSpan expression)
            , stop = Token.stopOf questionToken
            }
        in
          loop (Ast.ETry (expression, span))
        end
      else if Token.isPunct "." (current st) then
        let
          val _ = advance st
        in
          case #kind (current st) of
            Token.IntLit text =>
              let
                val indexToken = current st
                val index =
                  case Int.fromString text of
                    SOME value => value
                  | NONE => 0
                val _ = advance st
                val span =
                  { start = #start (Ast.exprSpan expression)
                  , stop = Token.stopOf indexToken
                  }
              in
                loop (Ast.ETupleIndex (index, expression, span))
              end
          | _ =>
              let
                val (field, fieldSpan) = expectIdent st "a field name"
                val span =
                  { start = #start (Ast.exprSpan expression)
                  , stop = #stop fieldSpan
                  }
              in
                loop (Ast.EField (field, expression, span))
              end
        end
      else expression
  in
    loop (parseAtom st)
  end

and parseAtom st =
  let val token = current st in
    case #kind token of
      Token.StringLit text =>
        (advance st; Ast.EString (text, #span token))

    | Token.ExtPoint (name, payload) =>
        (advance st; Ast.EExt (name, payload, #span token))

    | Token.ExtAttr (name, _) =>
        (advance st;
         failAt st
           "E2002"
           ("attribute `[@@" ^ name ^ " ...]` outside a declaration")
           (#span token)
           []
           ["attributes follow a `type`, `datatype` or `fun` declaration"])

    | Token.InterpString pieces =>
        let
          val _ = advance st
          val origin = #start (#span token)
          val fileId = Pos.file origin

          val line = ref (Pos.line origin)
          val column = ref (Pos.column origin + 1)
          val offset = ref (Pos.offset origin + 1)

          fun bump ch =
            if ch = #"\n" then
              (line := !line + 1; column := 1; offset := !offset + 1)
            else
              (column := !column + 1; offset := !offset + 1)

          fun padding codeOffset =
            let
              val prefixSpaces = codeOffset - (!line - 1) - (!column - 1)
            in
              String.concat
                [ Diag.repeat (Int.max (0, prefixSpaces), " ")
                , String.concat (List.tabulate (!line - 1, fn _ => "\n"))
                , Diag.repeat (Int.max (0, !column - 1), " ")
                ]
            end

          fun parsePiece piece =
            case piece of
              Token.PText text =>
                (List.app bump (String.explode text); Ast.IText text)
            | Token.PCode (code, codeOffset) =>
                let
                  val _ = bump #"$"
                  val _ = bump #"{"
                  val subTokens =
                    #tokens (Lexer.lexIn (fileId, padding codeOffset ^ code))
                  val subState =
                    { tokens = Array.fromList subTokens
                    , count = List.length subTokens
                    , index = ref 0
                    , diagnostics = ref []
                    , allowArrowFun = ref true
                    , stopAtWith = ref false
                    } : state
                  val expression =
                    ( let
                        val value = parseExpr subState
                      in
                        if atEnd subState then value
                        else
                          ( report subState "E2002" "expected `}`"
                              (#span (current subState)) [] []
                          ; value
                          )
                      end
                    ) handle Abort => Ast.EUnit (currentSpan subState)
                  val _ =
                    #diagnostics st :=
                      List.revAppend (!(#diagnostics subState),
                                     !(#diagnostics st))
                  val _ = List.app bump (String.explode code)
                  val _ = bump #"}"
                in
                  Ast.IExpr expression
                end
        in
          Ast.EInterp (List.map parsePiece pieces, #span token)
        end

    | Token.NatVar name =>
        (advance st; Ast.ENat (name, #span token))

    | Token.IntLit text =>
        let
          val _ = advance st
          val value =
            (case Int64.fromString text of
               SOME number => number
             | NONE =>
                 (failAt st "E2002" "integer literal is out of range"
                    (#span token) [] [];
                  Int64.fromInt 0))
            handle Overflow =>
              (failAt st "E2002" "integer literal is out of range"
                 (#span token) [] [];
               Int64.fromInt 0)
        in
          Ast.EInt (value, #span token)
        end

    | Token.FloatLit text =>
        let
          val _ = advance st
          val value =
            case Real.fromString text of
              SOME number => number
            | NONE => 0.0
        in
          Ast.EFloat (value, #span token)
        end

    | Token.Keyword "true" =>
        (advance st; Ast.EBool (true, #span token))

    | Token.Keyword "false" =>
        (advance st; Ast.EBool (false, #span token))

    | Token.Keyword "if" => parseIf st

    | Token.Keyword "let" => parseLet st
    | Token.Keyword "val" => parseImplicitLet st
    | Token.Keyword "arena" => parseArena st

    | Token.Keyword "case" => parseCase st

    | Token.Keyword "borrow" => parseBorrow st

    | Token.Punct "&" => parseBorrow st

    | Token.Keyword "fn" =>
        failAt st
          "E1001"
          "anonymous functions use `x => body`, not `fn`"
          (#span token)
          []
          ["write `list.map (values, x => x * 2)` or pass a function by name"]

    | Token.Ident name =>
        if !(#allowArrowFun st) andalso Token.isPunct "=>" (peek st 1) then
          let
            val _ = advance st
            val _ = advance st
            val param = {name = name, annot = NONE, span = #span token}
            val body = parseExpr st
            val span =
              { start = Token.startOf token
              , stop = #stop (Ast.exprSpan body)
              }
          in
            Ast.EFn ([param], NONE, body, span)
          end
        else
        let
          val _ = advance st
          fun scanQualified (qualified, offset) =
            if Token.isPunct "." (peek st offset) then
              case Token.identOf (peek st (offset + 1)) of
                SOME segment =>
                  scanQualified (qualified ^ "." ^ segment, offset + 2)
              | NONE => (qualified, offset)
            else (qualified, offset)
          val (qualifiedName, consumed) = scanQualified (name, 0)
          val nextToken = peek st consumed
        in
          if consumed > 0 andalso not (isBaseTerminator st nextToken) andalso
             (Token.isPunct "(" nextToken orelse startsAtom nextToken) then
            let
              fun skip 0 = ()
                | skip n = (advance st; skip (n - 1))
              val _ = skip consumed
            in
              parseQualifiedCall st token qualifiedName
            end
          else if consumed > 0 andalso segmentIsUpper qualifiedName then
            let
              val lastToken = peek st (consumed - 1)
              fun skip 0 = ()
                | skip n = (advance st; skip (n - 1))
              val _ = skip consumed
              val span =
                { start = Token.startOf token
                , stop = Token.stopOf lastToken
                }
            in
              Ast.EVar (qualifiedName, span)
            end
          else if Token.isPunct "(" (current st) then
            parseCall st token name
          else if startsAtom (current st) andalso
                  not (isBaseTerminator st (current st)) then
            let
              val next = current st
              val span =
                { start = Token.startOf token
                , stop = Token.stopOf next
                }
            in
              failAt st
                "E1003"
                "complete calls are required"
                span
                []
                [ "write `" ^ name ^ " (x)` or `" ^ name ^ " (x, y)`"
                , "partial application and implicit application are not supported"
                ]
            end
          else Ast.EVar (name, #span token)
        end

    | Token.Punct "[" =>
        let
          val startToken = token
          val _ = advance st
          fun elements acc =
            if Token.isPunct "]" (current st) then
              let
                val close = current st
                val _ = advance st
              in (List.rev acc, close) end
            else
              let
                val value = parseExpr st
                val acc = value :: acc
              in
                if Token.isPunct "," (current st) then
                  (advance st; elements acc)
                else
                  let
                    val close = current st
                    val _ = expectPunct st "]"
                  in (List.rev acc, close) end
              end
          val (values, close) = elements []
          val span =
            { start = Token.startOf startToken
            , stop = Token.stopOf close
            }
          val nilSpan =
            { start = Token.startOf close
            , stop = Token.stopOf close
            }
          fun build [] tail = tail
            | build (value :: rest) tail =
                Ast.EBin ("::", value, build rest tail, span)
        in
          build values (Ast.EVar ("Nil", nilSpan))
        end

    | Token.Punct "{" => parseRecord st

    | Token.Punct "(" =>
        if (case #kind (peek st 1) of
              Token.Op _ => Token.isPunct ")" (peek st 2)
            | _ => false)
        then
          let
            val openToken = token
            val _ = advance st
            val operator =
              case #kind (current st) of
                Token.Op text => text
              | _ =>
                  failAt st
                    "E2002"
                    "expected an operator name"
                    (#span (current st))
                    []
                    []
            val _ = advance st
            val close = current st
            val _ = advance st
            val name = "(" ^ operator ^ ")"
            val nameSpan =
              { start = Token.startOf openToken
              , stop = Token.stopOf close
              }
          in
            if Token.isPunct "(" (current st) then
              parseCall st openToken name
            else
              Ast.EVar (name, nameSpan)
          end
        else
        let
          fun scan offset depth =
            let val tok = peek st offset in
              if Token.isPunct "(" tok then scan (offset + 1) (depth + 1)
              else if Token.isPunct ")" tok then
                if depth = 1 then Token.isPunct "=>" (peek st (offset + 1))
                else scan (offset + 1) (depth - 1)
              else
                case #kind tok of
                  Token.Eof => false
                | _ => scan (offset + 1) depth
            end
          val arrowParameters = scan 0 0
          val _ = advance st
        in
          if arrowParameters andalso !(#allowArrowFun st) then
            let
              val params = parseParams st
              val _ = expectPunct st "=>"
              val body = parseExpr st
              val span =
                { start = Token.startOf token
                , stop = #stop (Ast.exprSpan body)
                }
            in
              Ast.EFn (params, NONE, body, span)
            end
          else if Token.isPunct ")" (current st) then
            let
              val close = current st
              val _ = advance st
              val span =
                { start = Token.startOf token
                , stop = Token.stopOf close
                }
            in
              Ast.EUnit span
            end
          else
            let
              val first = parseExpr st
              fun loop acc =
                if Token.isPunct "," (current st) then
                  let
                    val _ = advance st
                    val value = parseExpr st
                  in
                    loop (value :: acc)
                  end
                else
                  let
                    val close = current st
                    val _ = expectPunct st ")"
                    val values = first :: List.rev acc
                    val span =
                      { start = Token.startOf token
                      , stop = Token.stopOf close
                      }
                  in
                    case values of
                      [single] => single
                    | _ => Ast.ETuple (values, span)
                  end
            in
              loop []
            end
        end

    | _ =>
        failAt st
          "E2002"
          ("expected an expression, found " ^ Token.describe token)
          (#span token)
          []
          []
  end

and parseBorrow st =
  let
    val startToken = current st
    val ampersand = Token.isPunct "&" startToken
    val _ =
      if Token.isKeyword "borrow" (current st) orelse
         Token.isPunct "&" (current st)
      then advance st
      else
        failAt st
          "E2002"
          ("expected `borrow` or `&`, found " ^ Token.describe (current st))
          (#span (current st))
          []
          []
    val mutable =
      if Token.isKeyword "mut" (current st) then
        (advance st; true)
      else false
    val operand = parsePostfix st
    val span =
      { start = Token.startOf startToken
      , stop = #stop (Ast.exprSpan operand)
      }
  in
    Ast.EBorrow (mutable, ampersand, operand, span)
  end

and parseCase st =
  let
    val startToken = current st
    val _ = expectKeyword st "case"
    val scrutinee = parseExpr st
    val _ = expectKeyword st "of"
    fun branches acc =
      let
        val first = parsePattern st
        val alternatives = ref []
        val _ =
          while Token.isPunct "|" (current st) do
            (advance st; alternatives := parsePattern st :: !alternatives)
        val pattern = mkOrPattern (first :: List.rev (!alternatives))
        val guard =
          if Token.isKeyword "if" (current st) then
            let
              val _ = advance st
              val saved = !(#allowArrowFun st)
              val _ = #allowArrowFun st := false
              val condition = parseExpr st
              val _ = #allowArrowFun st := saved
            in
              SOME condition
            end
          else NONE
        val _ = expectPunct st "=>"
        val body = parseExpr st
        val branch = (pattern, guard, body)
      in
        if Token.isPunct "|" (current st) then
          (advance st; branches (branch :: acc))
        else
          (List.rev (branch :: acc), #stop (Ast.exprSpan body))
      end
    val (branchList, stop) = branches []
    val span = {start = Token.startOf startToken, stop = stop}
  in
    Ast.ECase (scrutinee, branchList, span)
  end

and startsPatternAtom token =
  case #kind token of
    Token.IntLit _ => true
  | Token.FloatLit _ => true
  | Token.StringLit _ => true
  | Token.Ident _ => true
  | Token.Keyword "true" => true
  | Token.Keyword "false" => true
  | Token.Punct "(" => true
  | Token.Punct "[" => true
  | Token.Punct "<<" => true
  | _ => false

and parsePattern st = parseConsPattern st

and parseConsPattern st =
  let
    val first = parseStringPattern st
  in
    if Token.isPunct "::" (current st) then
      let
        val _ = advance st
        val rest = parseConsPattern st
        val span =
          { start = #start (Ast.patternSpan first)
          , stop = #stop (Ast.patternSpan rest)
          }
        val pair = Ast.PTuple ([first, rest], span)
      in
        Ast.PConstructor ("Cons", SOME pair, span)
      end
    else first
  end

and parseStringPattern st =
  let
    val first = parsePatternAtom st
  in
    case first of
      Ast.PString (literal, NONE, literalSpan) =>
        if Token.isPunct "^" (current st) then
          let
            val _ = advance st
            val rest = parseStringPattern st
            val span =
              { start = #start literalSpan
              , stop = #stop (Ast.patternSpan rest)
              }
          in
            Ast.PString (literal, SOME rest, span)
          end
        else first
    | _ => first
  end

and parseBytesPattern st =
  let
    val startToken = current st
    val _ = advance st
    fun scan acc =
      case #kind (current st) of
        Token.IntLit text =>
          let
            val value =
              case Int64.fromString text of
                SOME number =>
                  if number < 0 orelse number > 255 then
                    ( failAt st "E2002"
                        "byte pattern literal must be between 0 and 255"
                        (#span (current st)) [] [];
                      Int64.fromInt 0 )
                  else number
              | NONE =>
                  ( failAt st "E2002" "invalid byte pattern literal"
                      (#span (current st)) [] [];
                    Int64.fromInt 0 )
            val _ = advance st
            val character = Char.chr (Int64.toInt value)
          in
            scan (acc ^ String.str character)
          end
      | Token.StringLit text =>
          (advance st; scan (acc ^ text))
      | Token.Punct "," =>
          (advance st; scan acc)
      | _ => acc
    val bytes = scan ""
    val (rest, close) =
      if Token.isPunct ">>" (current st) then
        let val token = current st
            val _ = advance st
        in (NONE, token) end
      else
        let
          val subpattern = parsePattern st
          val token = current st
          val _ = expectPunct st ">>"
        in
          (SOME subpattern, token)
        end
    val span =
      { start = Token.startOf startToken
      , stop = Token.stopOf close
      }
  in
    Ast.PBytes (bytes, rest, span)
  end

and parsePatternAtom st =
  let val token = current st in
    case #kind token of
      Token.Keyword "true" =>
        (advance st; Ast.PBool (true, #span token))
    | Token.Keyword "false" =>
        (advance st; Ast.PBool (false, #span token))
    | Token.IntLit text =>
        let
          val _ = advance st
          val value =
            (case Int64.fromString text of
               SOME number => number
             | NONE =>
                 (failAt st "E2002" "integer literal is out of range"
                    (#span token) [] [];
                  Int64.fromInt 0))
            handle Overflow =>
              (failAt st "E2002" "integer literal is out of range"
                 (#span token) [] [];
               Int64.fromInt 0)
        in
          Ast.PInt (value, #span token)
        end
    | Token.StringLit text =>
        (advance st; Ast.PString (text, NONE, #span token))
    | Token.Punct "<<" => parseBytesPattern st
    | Token.Ident "_" =>
        (advance st; Ast.PWildcard (#span token))
    | Token.Ident name =>
        let
          val _ = advance st
          fun segments (qualified, stop) =
            if Token.isPunct "." (current st) then
              case Token.identOf (peek st 1) of
                SOME segment =>
                  let val segmentToken = peek st 1 in
                    advance st;
                    advance st;
                    segments
                      (qualified ^ "." ^ segment,
                       Token.stopOf segmentToken)
                  end
              | NONE => (qualified, stop)
            else (qualified, stop)
          val (qualifiedName, _) = segments (name, Token.stopOf token)
        in
          if segmentIsUpper qualifiedName then
            let
              val argument =
                if startsPatternAtom (current st) then
                  SOME (parsePattern st)
                else NONE
              val stop =
                case argument of
                  SOME pattern => #stop (Ast.patternSpan pattern)
                | NONE => #stop (#span token)
              val span = {start = #start (#span token), stop = stop}
            in
              Ast.PConstructor (qualifiedName, argument, span)
            end
          else
            Ast.PVar (qualifiedName, #span token)
        end
    | Token.Punct "[" =>
        let
          val startToken = token
          val _ = advance st
          fun elements acc =
            if Token.isPunct "]" (current st) then
              let
                val close = current st
                val _ = advance st
              in (List.rev acc, close) end
            else
              let
                val value = parsePattern st
                val acc = value :: acc
              in
                if Token.isPunct "," (current st) then
                  (advance st; elements acc)
                else
                  let
                    val close = current st
                    val _ = expectPunct st "]"
                  in (List.rev acc, close) end
              end
          val (values, close) = elements []
          val span =
            { start = Token.startOf startToken
            , stop = Token.stopOf close
            }
          val nilSpan =
            { start = Token.startOf close
            , stop = Token.stopOf close
            }
          fun build [] tail = tail
            | build (value :: rest) tail =
                let val tailPattern = build rest tail in
                  Ast.PConstructor
                    ( "Cons"
                    , SOME (Ast.PTuple ([value, tailPattern], span))
                    , span
                    )
                end
        in
          build values (Ast.PConstructor ("Nil", NONE, nilSpan))
        end
    | Token.Punct "{" =>
        let
          val startToken = current st
          val _ = advance st
          fun fields acc =
            if Token.isPunct "}" (current st) then
              let val close = current st
                  val _ = advance st
              in (List.rev acc, close) end
            else
              let
                val (name, _) = expectIdent st "a record field name"
                val _ = expectPunct st "="
                val subpattern = parsePattern st
                val field = (name, subpattern)
              in
                if Token.isPunct "," (current st) then
                  (advance st; fields (field :: acc))
                else
                  let val close = current st
                      val _ = expectPunct st "}"
                  in (List.rev (field :: acc), close) end
              end
          val (fieldPatterns, close) = fields []
          val span =
            { start = Token.startOf startToken
            , stop = Token.stopOf close
            }
        in
          Ast.PRecord (fieldPatterns, span)
        end

    | Token.Punct "(" =>
        let
          val _ = advance st
          val first = parsePattern st
          val alternatives = ref []
          val _ =
            while Token.isPunct "|" (current st) do
              (advance st; alternatives := parsePattern st :: !alternatives)
          val pattern = mkOrPattern (first :: List.rev (!alternatives))
          fun rest acc =
            if Token.isPunct "," (current st) then
              (advance st; rest (parsePattern st :: acc))
            else List.rev acc
          val restList = rest []
          val close = current st
          val _ = expectPunct st ")"
          val span =
            { start = Token.startOf token
            , stop = Token.stopOf close
            }
        in
          case restList of
            [] => pattern
          | _ => Ast.PTuple (pattern :: restList, span)
        end
    | _ =>
        failAt st
          "E2002"
          ("expected a pattern, found " ^ Token.describe token)
          (#span token)
          []
          []
  end

and parseRecord st =
  let
    val startToken = current st
    val _ = expectPunct st "{"

    fun looksLikeUpdate st =
      case Token.identOf (current st) of
        NONE => false
      | SOME _ =>
          let
            fun scan offset depth =
              case #kind (peek st offset) of
                Token.Eof => false
              | Token.Punct "(" => scan (offset + 1) (depth + 1)
              | Token.Punct "[" => scan (offset + 1) (depth + 1)
              | Token.Punct "{" => scan (offset + 1) (depth + 1)
              | Token.Punct ")" =>
                  if depth > 0 then scan (offset + 1) (depth - 1) else false
              | Token.Punct "]" =>
                  if depth > 0 then scan (offset + 1) (depth - 1) else false
              | Token.Punct "}" => depth > 0 andalso scan (offset + 1) (depth - 1)
              | Token.Ident "with" => depth = 0
              | Token.Punct "=" => false
              | Token.Punct "," => false
              | _ => scan (offset + 1) depth
          in
            scan 1 0
          end

    fun expectWith st =
      let val token = current st in
        case Token.identOf token of
          SOME "with" => advance st
        | _ =>
            failAt st
              "E2002"
              ("expected `with`, found " ^ Token.describe token)
              (#span token)
              []
              []
      end

    fun fields acc =
      if Token.isPunct "}" (current st) then
        let val close = current st
            val _ = advance st
        in (List.rev acc, close) end
      else
        let
          val (name, _) = expectIdent st "a field name"
          val _ = expectPunct st "="
          val value = parseExpr st
          val field = (name, value)
        in
          if Token.isPunct "," (current st) then
            (advance st; fields (field :: acc))
          else
            let val close = current st
                val _ = expectPunct st "}"
            in (List.rev (field :: acc), close) end
        end
    val isUpdate = looksLikeUpdate st
    val savedStopAtWith = !(#stopAtWith st)
    val _ = if isUpdate then #stopAtWith st := true else ()
    val base = if isUpdate then SOME (parsePostfix st) else NONE
    val _ = #stopAtWith st := savedStopAtWith
    val _ = if isUpdate then expectWith st else ()
    val (fields, close) = fields []
    val span =
      { start = Token.startOf startToken
      , stop = Token.stopOf close
      }
  in
    case base of
      SOME operand => Ast.ERecordUpdate (operand, fields, span)
    | NONE => Ast.ERecord (fields, span)
  end

and parseQualifiedCall st nameToken name =
  if Token.isPunct "(" (current st) then
    parseCall st nameToken name
  else
    let
      fun loop acc =
        if startsAtom (current st) then
          let
            val argument = parsePostfix st
            val _ = ignore argument
          in
            loop (argument :: acc)
          end
        else List.rev acc
      val arguments = loop []
      val stop =
        case arguments of
          [] => Token.stopOf nameToken
        | _ => #stop (Ast.exprSpan (List.last arguments))
      val span =
        { start = Token.startOf nameToken
        , stop = stop
        }
    in
      Ast.ECall (name, arguments, span)
    end

and parseCall st nameToken name =
  let
    val _ = expectPunct st "("
    fun parseArgs acc =
      let val argument = parseExpr st in
        if Token.isPunct "," (current st) then
          (advance st; parseArgs (argument :: acc))
        else
          let
            val close = current st
            val _ = expectPunct st ")"
            val span =
              { start = Token.startOf nameToken
              , stop = Token.stopOf close
              }
          in
            Ast.ECall (name, List.rev (argument :: acc), span)
          end
      end
  in
    if Token.isPunct ")" (current st) then
      let
        val close = current st
        val _ = advance st
        val span =
          { start = Token.startOf nameToken
          , stop = Token.stopOf close
          }
      in
        Ast.ECall (name, [], span)
      end
    else parseArgs []
  end

and parseIf st =
  let
    val startToken = current st
    val _ = expectKeyword st "if"
    val condition = parseExpr st
    val _ = expectKeyword st "then"
    val thenBranch = parseExpr st
    val _ = expectKeyword st "else"
    val elseBranch = parseExpr st
    val span =
      { start = Token.startOf startToken
      , stop = #stop (Ast.exprSpan elseBranch)
      }
  in
    Ast.EIf (condition, thenBranch, elseBranch, span)
  end

and parseLet st = parseBlock st "let" false

and parseArena st = parseBlock st "arena" true

and parseImplicitLet st = parseBlockBindings st (current st) "val" false

and parseBlock st keyword isArena =
  let
    val startToken = current st
    val _ = expectKeyword st keyword
  in
    parseBlockBindings st startToken keyword isArena
  end

and parseBlockBindings st startToken keyword isArena =
  let
    fun parseBindings acc =
      let val token = current st in
        if Token.isKeyword "guard" token then
          parseBindings (parseGuardBinding st :: acc)
        else if Token.isKeyword "val" token then
          let
            val _ = advance st
            val pattern = parsePattern st
            val annot =
              if Token.isPunct ":" (current st) then (advance st; SOME (parseTy st))
              else NONE
            val _ =
              case (pattern, annot) of
                (Ast.PVar _, _) => ()
              | (_, SOME _) =>
                  report st
                    "E2002"
                    "a type annotation on a destructuring binding is not supported"
                    (Ast.patternSpan pattern)
                    []
                    ["annotate the bound names, or use `val name : type = ...`"]
              | _ => ()
            val _ = expectPunct st "="
            val value = parseExpr st
            val span =
              { start = Token.startOf token
              , stop = #stop (Ast.exprSpan value)
              }
            val binding =
              case pattern of
                Ast.PVar (name, _) =>
                  Ast.BVal
                    { name = name
                    , annot = annot
                    , value = value
                    , span = span
                    }
              | _ =>
                  Ast.BPat
                    { pattern = pattern
                    , value = value
                    , span = span
                    }
          in
            parseBindings (binding :: acc)
          end
        else if Token.isKeyword "fun" token then
          let
            val _ = advance st
            val (name, nameSpan) = expectIdent st "a function name"
            val params =
              if Token.isPunct "(" (current st) then
                (advance st; parseParams st)
              else
                ( failAt st
                    "E1004"
                    "function declaration requires a parameter list"
                    (#span (current st))
                    []
                    ["write `fun " ^ name ^ " () = ...`"]
                ; [] )
            val result =
              if Token.isPunct ":" (current st) then
                (advance st; SOME (parseTy st))
              else NONE
            val _ = expectPunct st "="
            val body = parseExpr st
            val span =
              { start = Token.startOf token
              , stop = #stop (Ast.exprSpan body)
              }
            val binding =
              Ast.BFun
                { name = name
                , nameSpan = nameSpan
                , params = params
                , result = result
                , body = body
                , span = span
                }
          in
            parseBindings (binding :: acc)
          end
        else if null acc then
          failAt st
            "E2002"
            ("an `" ^ keyword ^ "` needs at least one `val` binding")
            (#span token)
            []
            []
        else
          let
            val _ = expectKeyword st "in"
            val body = parseExpr st
            val endToken = current st

            val hasEnd = Token.isKeyword "end" endToken
            val _ = if hasEnd then advance st else ()
            val span =
              { start = Token.startOf startToken
              , stop =
                  if hasEnd then Token.stopOf endToken
                  else #stop (Ast.exprSpan body)
              }
          in
            if isArena then
              Ast.EArena (List.rev acc, body, span)
            else
              Ast.ELet (List.rev acc, body, span)
          end
      end
  in
    parseBindings []
  end

and parseGuardBinding st =
  let
    val startToken = current st
    val _ = expectKeyword st "guard"
    val savedIndex = !(#index st)
    val savedDiagnostics = !(#diagnostics st)
    val savedArrowFun = !(#allowArrowFun st)
    fun restore () =
      ( #index st := savedIndex
      ; #diagnostics st := savedDiagnostics
      ; #allowArrowFun st := savedArrowFun
      )
    fun finish (pattern, value) =
      let
        val _ = expectKeyword st "else"
        val fallback = parseExpr st
        val span =
          { start = Token.startOf startToken
          , stop = #stop (Ast.exprSpan fallback)
          }
      in
        Ast.BGuard
          { pattern = pattern
          , value = value
          , fallback = fallback
          , span = span
          }
      end
    fun parseBoolean () =
      let val condition = parseExpr st
      in finish (NONE, condition) end
    val patternAttempt =
      (SOME (parsePattern st)) handle Abort => NONE
  in
    case patternAttempt of
      SOME pattern =>
        if Token.isPunct "<-" (current st) then
          let
            val _ = advance st
            val value = parseExpr st
          in
            finish (SOME pattern, value)
          end
        else
          (restore (); parseBoolean ())
    | NONE =>
        (restore (); parseBoolean ())
  end

and parseImport st =
  let
    val startToken = current st
    val _ = advance st
    val (first, firstSpan) = expectIdent st "a module name"
    fun segments (path, stop) =
      if Token.isPunct "/" (current st) then
        let
          val _ = advance st
          val (segment, segmentSpan) =
            expectIdent st "a module name segment"
        in
          segments (path @ [segment], #stop segmentSpan)
        end
      else (path, stop)
    val (path, stop) = segments ([first], #stop firstSpan)

    fun parseImportedName context =
      if Token.isPunct "(" (current st) then
        let
          val openToken = current st
          val _ = advance st
          val operator =
            case #kind (current st) of
              Token.Op text => (advance st; text)
            | Token.Punct text =>
                if Lexer.isReservedOperator text then (advance st; text)
                else
                  failAt st
                    "E2002"
                    ("expected an operator name, found " ^
                     Token.describe (current st))
                    (#span (current st))
                    []
                    []
            | _ =>
                failAt st
                  "E2002"
                  ("expected an operator name, found " ^
                   Token.describe (current st))
                  (#span (current st))
                  []
                  []
          val close = current st
          val _ = expectPunct st ")"
          val span =
            { start = Token.startOf openToken
            , stop = Token.stopOf close
            }
        in
          ("(" ^ operator ^ ")", span)
        end
      else expectIdent st context
    fun optionalAlias context stop =
      case Token.identOf (current st) of
        SOME "as" =>
          let
            val _ = advance st
            val (name, nameSpan) = parseImportedName context
          in
            (SOME name, #stop nameSpan)
          end
      | _ => (NONE, stop)
    val (unqualified, stop) =
      if Token.isPunct "." (current st) then
        let
          val _ = advance st
          val _ = expectPunct st "{"
          fun items acc =
            if Token.isPunct "}" (current st) then
              let
                val close = current st
                val _ = advance st
              in
                (List.rev acc, #stop (#span close))
              end
            else
              let
                val importType = Token.isKeyword "type" (current st)
                val _ = if importType then advance st else ()
                val (name, _) = parseImportedName "an imported name"
                val (alias, _) =
                  optionalAlias
                    "an import alias"
                    (#stop (#span (current st)))
                val item =
                  if importType then Ast.ImportType (name, alias)
                  else Ast.ImportValue (name, alias)
                val _ =
                  if Token.isPunct "," (current st) then advance st
                  else if not (Token.isPunct "}" (current st)) then
                    failAt st
                      "E2002"
                      "expected `,` or `}` in an import list"
                      (#span (current st))
                      []
                      []
                  else ()
              in
                items (item :: acc)
              end
          val (items, closeStop) = items []
        in
          (items, closeStop)
        end
      else ([], stop)
    val (alias, stop) = optionalAlias "a module alias" stop
    val _ =
      if Token.isPunct "." (current st) then
        failAt st
          "E2002"
          "`as` must come after the import list"
          (#span (current st))
          []
          ["write `import module.{name} as Alias`"]
      else ()
    val span = { start = Token.startOf startToken, stop = stop }
  in
    Ast.DImport
      { path = path
      , alias = alias
      , unqualified = unqualified
      , span = span
      }
  end

and parseAttributes st =
  let
    fun loop acc =
      case #kind (current st) of
        Token.ExtAttr (name, payload) =>
          let
            val token = current st
            val _ = advance st
          in loop ((name, payload, #span token) :: acc) end
      | _ => List.rev acc
  in
    loop []
  end

and withAttributes declaration attributes =
  if null attributes then declaration
  else
    let
      val span = Ast.declSpan declaration
      val (_, _, lastAttribute) = List.last attributes
      val span' =
        { start = #start span
        , stop = #stop lastAttribute
        }
    in
      case declaration of
        Ast.DFunClause {name, nameSpan, params, result, recursive, body, ...} =>
          Ast.DFunClause
            { name = name, nameSpan = nameSpan, params = params
            , result = result, recursive = recursive, body = body
            , span = span', attributes = attributes
            }
      | Ast.DFun {name, nameSpan, params, result, recursive, body, ...} =>
          Ast.DFun
            { name = name, nameSpan = nameSpan, params = params
            , result = result, recursive = recursive, body = body
            , span = span', attributes = attributes
            }
      | Ast.DType {name, declared, fields, ...} =>
          Ast.DType
            { name = name, declared = declared, fields = fields
            , span = span', attributes = attributes
            }
      | Ast.DDatatype {name, params, declared, constructors, ...} =>
          Ast.DDatatype
            { name = name, params = params, declared = declared
            , constructors = constructors
            , span = span', attributes = attributes
            }
      | Ast.DAlias _ => declaration
      | Ast.DImport _ => declaration
      | Ast.DExternRecord _ => declaration
      | Ast.DExternType _ => declaration
    end

and parseDecl st =
  let
    val token = current st
    fun finish declaration =
      let val attributes = parseAttributes st
      in withAttributes declaration attributes end
  in
    if Token.isKeyword "fun" token orelse Token.isKeyword "rec" token then
      finish (parseFunctionDeclaration st)
    else if Token.isKeyword "type" token then finish (parseTypeDeclaration st)
    else if Token.isKeyword "datatype" token then
      finish (parseDatatypeDeclaration st)
    else
      case #kind token of
        Token.ExtAttr (name, _) =>
          (advance st;
           failAt st
             "E2002"
             ("attribute `[@@" ^ name ^ " ...]` outside a declaration")
             (#span token)
             []
             ["attributes follow a `type`, `datatype` or `fun` declaration"])
      | _ =>
      case Token.identOf token of
        SOME "import" => parseImport st
      | SOME "extern" => parseExternDeclaration st
      | SOME "open" =>
          failAt st
            "E2002"
            "`open` is not supported"
            (#span token)
            []
            [ "use `import module.{name}` or a qualified `Module.name`" ]
      | _ =>
          failAt st
            "E2002"
            ("expected a function or type declaration, found " ^
             Token.describe token)
            (#span token)
            []
            ["v0 has module-level `fun` and `type` declarations"]
  end

end
