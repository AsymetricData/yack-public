structure LspRename =
struct
  open LspProtocol
  open LspText
  open LspState

  type occurrence =
    { entry : Driver.sourceEntry
    , start : int
    , stop : int
    , declaration : bool
    }

  type target =
    { name : string
    , occurrences : occurrence list
    , at : int * int
    , crossFile : bool
    , modulePath : string option
    }

  fun isWordChar character =
    Char.isAlphaNum character orelse character = #"_" orelse character = #"'"

  fun spanOffsets (span : Diag.span) =
    (Pos.offset (#start span), Pos.offset (#stop span))

  fun cursorOffset (entry : Driver.sourceEntry) line character =
    let
      val text = Source.text (#map entry)
      val size = String.size text
      val lineText = Source.lineText (#map entry, line + 1)
      val byteColumn = characterToByteColumn (lineText, character)
      fun lineStart index currentLine =
        if currentLine >= line orelse index >= size then index
        else if String.sub (text, index) = #"\n" then
          lineStart (index + 1) (currentLine + 1)
        else lineStart (index + 1) currentLine
    in
      lineStart 0 0 + byteColumn
    end

  fun containsOffset cursor (start, stop) =
    start <= cursor andalso cursor <= stop

  fun findWordOffset (text, start, limit, word) =
    let
      val width = String.size word
      val size = String.size text
      val start = Int.max (0, start)
      val limit = Int.min (size, limit)
      fun boundaryBefore index =
        index = 0 orelse not (isWordChar (String.sub (text, index - 1)))
      fun boundaryAfter index =
        index + width >= size orelse not (isWordChar (String.sub (text, index + width)))
      fun loop index =
        if width = 0 orelse index + width > limit then NONE
        else if String.substring (text, index, width) = word andalso
                boundaryBefore index andalso boundaryAfter index then
          SOME index
        else loop (index + 1)
    in
      loop start
    end

  fun textOf entry = Source.text (#map entry)

  fun syntheticEntry entry = String.isPrefix "<" (#path entry)

  val sourceName = LspNames.sourceName

  fun identifierEnd (text, start) =
    let
      val size = String.size text
      fun loop index =
        if index < size andalso isWordChar (String.sub (text, index))
        then loop (index + 1) else index
    in
      loop start
    end

  fun lastIdentifierStart (text, from, limit, stopAtParen) =
    let
      val size = String.size text
      val limit = Int.min (size, limit)
      fun loop (index, last) =
        if index >= limit then last
        else
          case String.sub (text, index) of
            #"(" => if stopAtParen then last else loop (index + 1, last)
          | character =>
              if isWordChar character andalso
                 (index = from orelse
                  not (isWordChar (String.sub (text, index - 1))))
              then loop (index + 1, SOME index)
              else loop (index + 1, last)
    in
      loop (from, NONE)
    end

  fun sourceOffsetsOfBinding (entry, binding) =
    let
      val text = textOf entry
      val (start, stop) = spanOffsets (#span binding)
      val name = sourceName (#name binding)
      val width = String.size name
    in
      case findWordOffset (text, start, stop, name) of
        SOME offset => (offset, offset + width)
      | NONE => (start, Int.min (stop, start + width))
    end

  fun sourceOffsetsOfUse (entry, binding, use) =
    let
      val text = textOf entry
      val (start, stop) = spanOffsets (#span use)
      val member =
        case #kind use of
          Resolve.Call => lastIdentifierStart (text, start, stop, true)
        | Resolve.Read => lastIdentifierStart (text, start, stop, false)
      val start = case member of SOME offset => offset | NONE => start
    in
      (start, identifierEnd (text, start))
    end

  fun bindingOffsets entry binding = sourceOffsetsOfBinding (entry, binding)
  fun useOffsets entry binding use = sourceOffsetsOfUse (entry, binding, use)

  fun entryForSpan (checked : Driver.checked) span =
    entryForFile (#sources checked) (Pos.file (#start span))

  fun occurrencesOfBinding (checked : Driver.checked, binding) =
    let
      val id = #id binding
      val declaration =
        case entryForSpan checked (#span binding) of
          NONE => []
        | SOME entry =>
            if syntheticEntry entry then []
            else
              let val (start, stop) = sourceOffsetsOfBinding (entry, binding)
              in [{entry = entry, start = start, stop = stop, declaration = true}]
              end
      val uses =
        List.mapPartial
          (fn use =>
            if #binding use <> id then NONE
            else
              case entryForSpan checked (#span use) of
                NONE => NONE
              | SOME entry =>
                  if syntheticEntry entry then NONE
                  else
                    let
                      val (start, stop) =
                        sourceOffsetsOfUse (entry, binding, use)
                    in
                      SOME
                        { entry = entry
                        , start = start
                        , stop = stop
                        , declaration = false
                        }
                    end)
          (#uses (#resolution checked))
    in
      declaration @ uses
    end

  fun bindingAt (checked : Driver.checked, entry, fileId, cursor) =
    let
      val bindings = #bindings (#resolution checked)
      val uses = #uses (#resolution checked)
      fun inFile span = Pos.file (#start span) = fileId
      fun editable binding =
        case entryForSpan checked (#span binding) of
          SOME entry => not (syntheticEntry entry)
        | NONE => false
      fun atBinding binding =
        if not (inFile (#span binding)) orelse
           not (editable binding)
        then NONE
        else
          let val offsets = sourceOffsetsOfBinding (entry, binding) in
            if containsOffset cursor offsets then SOME binding else NONE
          end
      fun atUse use =
        if not (inFile (#span use)) then NONE
        else
          case List.find (fn binding => #id binding = #binding use) bindings of
            NONE => NONE
          | SOME binding =>
              if not (editable binding) then NONE
              else
                let
                  val offsets = sourceOffsetsOfUse (entry, binding, use)
                in
                  if containsOffset cursor offsets then SOME binding else NONE
                end
      fun firstSome [] = NONE
        | firstSome (value :: rest) =
            (case value of SOME found => SOME found | NONE => firstSome rest)
    in
      firstSome (List.map atBinding bindings @ List.map atUse uses)
    end

  val modulePathOfBinding = LspNames.modulePathOfBinding

  fun valueTarget (checked, entry, fileId, cursor) =
    case bindingAt (checked, entry, fileId, cursor) of
      NONE => NONE
      | SOME binding =>
          let
            val occurrences = occurrencesOfBinding (checked, binding)
            val path = #path entry
            val current =
              List.filter
                (fn occurrence => #path (#entry occurrence) = path)
                occurrences
            fun containing (occurrence : occurrence) =
              containsOffset cursor
                (#start occurrence, #stop occurrence)
            val at =
              case List.find containing current of
                SOME occurrence => (#start occurrence, #stop occurrence)
              | NONE =>
                  (case current of
                     occurrence :: _ =>
                       (#start occurrence, #stop occurrence)
                   | [] => (cursor, cursor))
            val name =
              case occurrences of
                occurrence :: _ =>
                  let
                    val text = textOf (#entry occurrence)
                    val width = #stop occurrence - #start occurrence
                  in
                    String.substring (text, #start occurrence, width)
                  end
              | [] => sourceName (#name binding)
          in
            SOME
              { name = name
              , occurrences = occurrences
              , at = at
              , crossFile = true
              , modulePath = modulePathOfBinding binding
              }
          end

  fun declaredTypeNames program fileId =
    List.foldl
      (fn (declaration, names) =>
        case declaration of
          Ast.DType {name, span, ...} =>
            if Pos.file (#start span) = fileId then name :: names else names
        | Ast.DAlias {name, span, ...} =>
            if Pos.file (#start span) = fileId then name :: names else names
        | Ast.DDatatype {name, span, ...} =>
            if Pos.file (#start span) = fileId then name :: names else names
        | _ => names)
      []
      program

  fun identifierTokens text =
    let val lexed = Lexer.lex text in
      List.mapPartial
        (fn token =>
          case #kind token of
            Token.Ident name => SOME (name, spanOffsets (#span token))
          | _ => NONE)
        (#tokens lexed)
    end

  fun typeTarget checked entry fileId cursor =
    let
      val program = #program checked
      val names = declaredTypeNames program fileId
      val tokens = identifierTokens (textOf entry)
      fun isTypeName name = List.exists (fn candidate => candidate = name) names
      fun cursorToken () =
        List.find
          (fn (name, offsets) =>
            isTypeName name andalso containsOffset cursor offsets)
          tokens
    in
      case cursorToken () of
        NONE => NONE
      | SOME (name, at) =>
          let
            val bindings = #bindings (#resolution checked)
            val namedBindings =
              List.filter
                (fn binding =>
                  #name binding = name andalso
                  Pos.file (#start (#span binding)) = fileId)
                bindings
            val excluded =
              List.map (fn binding => sourceOffsetsOfBinding (entry, binding)) namedBindings @
              List.map
                (fn use =>
                  case List.find
                         (fn binding => #id binding = #binding use)
                         namedBindings of
                    SOME binding => sourceOffsetsOfUse (entry, binding, use)
                  | NONE => (0, 0))
                (List.filter
                   (fn use => Pos.file (#start (#span use)) = fileId)
                   (#uses (#resolution checked)))
            fun overlaps (start, stop) =
              List.exists
                (fn (otherStart, otherStop) =>
                  start < otherStop andalso otherStart < stop)
                excluded
            val spans =
              List.mapPartial
                (fn (candidate, offsets) =>
                  if candidate = name andalso not (overlaps offsets)
                  then SOME offsets else NONE)
                tokens
          in
            if List.null spans then NONE
            else
              let
                val occurrences =
                  List.map
                    (fn (start, stop) =>
                      { entry = entry
                      , start = start
                      , stop = stop
                      , declaration = false
                      })
                    (spansOf spans)
              in
                SOME
                  { name = name
                  , occurrences = occurrences
                  , at = at
                  , crossFile = false
                  , modulePath = NONE
                  }
              end
          end
    end

  and spansOf spans = dedupe (sortSpans spans)

  and sortSpans spans =
    let
      fun insert ((start, stop), []) = [(start, stop)]
        | insert ((start, stop), (other as (otherStart, _)) :: rest) =
            if start <= otherStart then (start, stop) :: other :: rest
            else other :: insert ((start, stop), rest)
    in
      List.foldl (fn (span, sorted) => insert (span, sorted)) [] spans
    end

  and dedupe [] = []
    | dedupe [span] = [span]
    | dedupe (first :: second :: rest) =
        if first = second then dedupe (second :: rest)
        else first :: dedupe (second :: rest)

  fun targetAt checked entry fileId line character =
    let val cursor = cursorOffset entry line character in
      case valueTarget (checked, entry, fileId, cursor) of
        SOME target => SOME target
      | NONE => typeTarget checked entry fileId cursor
    end

  fun validName name =
    let val size = String.size name in
      size > 0 andalso
      (Char.isAlpha (String.sub (name, 0)) orelse
       String.sub (name, 0) = #"_") andalso
      CharVector.all isWordChar name
    end

  fun isOperatorName name =
    let val size = String.size name in
      size >= 3 andalso String.isPrefix "(" name andalso
      String.isSuffix ")" name andalso
      List.all Lexer.isOperatorChar
        (String.explode (String.substring (name, 1, size - 2)))
    end

  fun renameKindMismatch (state, uri, line, character, newName) =
    let
      val text =
        case findDoc state uri of
          SOME document => #text document
        | NONE => ""
      val entry =
        { id = 0, path = uriToPath uri, map = Source.create text }
      val lineText = Source.lineText (#map entry, line + 1)
      val index = characterToByteColumn (lineText, character)
      val cursor = cursorOffset entry line character
      fun onOperator token =
        case #kind token of
          Token.Op _ =>
            let val (start, stop) = spanOffsets (#span token) in
              containsOffset cursor (start, stop)
            end
        | _ => false
      val targetIsOperator =
        List.exists onOperator (#tokens (Lexer.lex text))
    in
      if targetIsOperator andalso validName newName then
        SOME
          "cannot rename an operator to an identifier: use an operator name such as `(<++>)`"
      else if not targetIsOperator andalso isOperatorName newName then
        SOME "cannot rename an identifier to an operator: use an identifier name"
      else NONE
    end

  fun textEdit entry ((start, stop), newName) =
    obj
      [ ("range",
          obj
            [ ("start", lspPositionOfOffset entry start)
            , ("end", lspPositionOfOffset entry stop)
            ])
      , ("newText", str newName)
      ]

  fun prepareRenameAt state uri line character =
    case checkedOf state uri of
      NONE => jsonNull
    | SOME checked =>
        let
          val path = uriToPath uri
          val fileId = fileIdOf checked path
        in
          case entryForFile (#sources checked) fileId of
            NONE => jsonNull
          | SOME entry =>
              (case targetAt checked entry fileId line character of
                 NONE => jsonNull
               | SOME target =>
                   let val (start, stop) = #at target in
                     obj
                       [ ("range",
                           obj
                             [ ("start", lspPositionOfOffset entry start)
                             , ("end", lspPositionOfOffset entry stop)
                             ])
                       , ("placeholder", str (#name target))
                       ]
                   end)
        end

  val importLines = LspNames.importLines
  val trimSubstring = LspNames.trimSubstring
  val importPathAndItems = LspNames.importPathAndItems

  fun importItemOffset (text, name, expected) =
    let
      fun inLine (lineOffset, line) =
        case importPathAndItems line of
          NONE => NONE
        | SOME (path, rest, openIndex, closeIndex) =>
            if (case expected of SOME value => value <> path | NONE => false)
            then NONE
            else
              let
                fun itemOffset (start, stop) =
                  let
                    val item = trimSubstring (rest, start, stop)
                    val words = String.tokens Char.isSpace item
                    val original =
                      case words of
                        first :: _ => first
                      | [] => ""
                  in
                    if original <> name then NONE
                    else
                      let
                        fun leading index =
                          if index < stop andalso
                             Char.isSpace (String.sub (rest, index))
                          then leading (index + 1) else index
                        val start = leading start
                      in
                        SOME (lineOffset + openIndex + start)
                      end
                  end
                fun loop (start, acc) =
                  let
                    fun findComma index =
                      if index >= closeIndex then NONE
                      else if String.sub (rest, index) = #","
                      then SOME index
                      else findComma (index + 1)
                  in
                    case findComma start of
                      NONE =>
                        (case acc of
                           SOME offset => SOME offset
                         | NONE => itemOffset (start, closeIndex))
                    | SOME comma =>
                        (case acc of
                           SOME offset => SOME offset
                         | NONE => loop (comma + 1, itemOffset (start, comma)))
                  end
              in
                loop (openIndex, NONE)
              end
    in
      let
        fun walk [] = NONE
          | walk ((offset, line) :: rest) =
              (case inLine (offset, line) of
                 SOME found => SOME found
               | NONE => walk rest)
      in
        walk (importLines text)
      end
    end

  val selectiveAlias : string * string -> string option = LspNames.selectiveAlias

  fun importEditsFor (checked : Driver.checked, target : target, name) =
    let
      val expected = #modulePath target
      val usePaths =
        List.foldl
          (fn (occurrence : occurrence, paths) =>
            let val path = #path (#entry occurrence) in
              if List.exists (fn candidate => candidate = path) paths then paths
              else path :: paths
            end)
          []
          (#occurrences target)
      fun allowed entry =
        if syntheticEntry entry then false
        else
          case expected of
            SOME _ => true
            | NONE =>
                List.exists (fn path => path = #path entry) usePaths
      val edits =
        List.foldl
          (fn (entry, acc) =>
            if not (allowed entry) then acc
            else
              case importItemOffset (textOf entry, name, expected) of
                SOME offset =>
                  (#path entry, offset, offset + String.size name) :: acc
              | NONE => acc)
          []
          (#sources checked)
    in
      edits
    end

  fun renameAt state uri line character newName =
    if not (validName newName) then jsonNull
    else
      case checkedOf state uri of
        NONE => jsonNull
      | SOME checked =>
          let
            val path = uriToPath uri
            val fileId = fileIdOf checked path
          in
            case entryForFile (#sources checked) fileId of
              NONE => jsonNull
            | SOME entry =>
                (case targetAt checked entry fileId line character of
                   NONE => jsonNull
                 | SOME target =>
                     let
                       val name = #name target
                       fun tokenOf occurrence =
                         let
                           val text = textOf (#entry occurrence)
                           val width = #stop occurrence - #start occurrence
                         in
                           String.substring (text, #start occurrence, width)
                         end
                       fun keepAlias occurrence =
                         if #declaration occurrence then false
                         else
                           let
                             val text = textOf (#entry occurrence)
                             val token = tokenOf occurrence
                           in
                             case selectiveAlias (text, name) of
                               SOME alias => alias <> name andalso token = alias
                             | NONE => false
                           end
                       val occurrenceEdits =
                         List.foldl
                           (fn (occurrence : occurrence, edits) =>
                             if keepAlias occurrence then edits
                             else
                               (#path (#entry occurrence),
                                #start occurrence,
                                #stop occurrence) :: edits)
                           []
                           (#occurrences target)
                       val importEdits =
                         if #crossFile target then
                           importEditsFor (checked, target, name)
                         else []
                       val edits = occurrenceEdits @ importEdits
                       fun dedupe [] = []
                         | dedupe (edit :: rest) =
                             let
                               fun same (path, start) =
                                 let val (otherPath, otherStart, _) = edit in
                                   path = otherPath andalso start = otherStart
                                 end
                               val (path, start, _) = edit
                             in
                               edit ::
                               dedupe
                                 (List.filter
                                    (fn candidate => not (same
                                       (let val (p, s, _) = candidate in (p, s) end)))
                                    rest)
                             end
                       val edits = dedupe edits
                       fun entryOfPath candidate =
                         List.find (fn entry => #path entry = candidate)
                           (#sources checked)
                       fun group (edits, groups) =
                         case edits of
                           [] => groups
                         | (editPath, start, stop) :: rest =>
                             let
                               fun add [] = [(editPath, [(start, stop)])]
                                 | add ((candidate, items) :: others) =
                                     if candidate = editPath then
                                       (candidate, (start, stop) :: items) ::
                                       others
                                     else
                                       (candidate, items) :: add others
                             in
                               group (rest, add groups)
                             end
                       val groups = group (edits, [])
                       val changes =
                         List.mapPartial
                           (fn (groupPath, items) =>
                             case entryOfPath groupPath of
                               NONE => NONE
                               | SOME sourceEntry =>
                                   SOME
                                     ( uriOfPath state groupPath
                                     , arr
                                         (List.map
                                            (fn offsets =>
                                              textEdit sourceEntry
                                                (offsets, newName))
                                            items)
                                     ))
                           groups
                     in
                       obj [ ("changes", obj changes) ]
                     end)
          end

end
