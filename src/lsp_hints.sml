structure LspHints =
struct
  open LspProtocol
  open LspText
  open LspAst
  open LspState

  fun bindingNames program =
    let
      val names = ref []
      fun add (span, name) = names := (annotatedStart span, name) :: !names
      fun addPattern pattern =
        case pattern of
          Ast.PVar (name, span) => add (span, name)
        | Ast.PString (_, SOME inner, _) => addPattern inner
        | Ast.PBytes (_, SOME inner, _) => addPattern inner
        | Ast.PConstructor (_, SOME inner, _) => addPattern inner
        | Ast.PTuple (patterns, _) => List.app addPattern patterns
        | Ast.PRecord (fields, _) =>
            List.app (fn (_, subpattern) => addPattern subpattern) fields
        | _ => ()
      fun walk expression =
        case expression of
          Ast.ELet (bindings, body, _) =>
            (List.app
               (fn binding =>
                 case binding of
                   Ast.BVal {name, annot, span, value} =>
                     (add (span, name); walk value)
                 | Ast.BPat {pattern, value, span} =>
                     (names := (annotatedStart span, "") :: !names;
                      addPattern pattern;
                      walk value)
                 | Ast.BFun {body, ...} => walk body
                 | Ast.BGuard {pattern, value, fallback, span} =>
                     (names := (annotatedStart span, "") :: !names;
                      (case pattern of
                         SOME pattern => addPattern pattern
                       | NONE => ());
                      walk value;
                      walk fallback))
               bindings;
             walk body)
        | Ast.EArena (bindings, body, _) =>
            (List.app
               (fn binding =>
                 case binding of
                   Ast.BVal {name, annot, span, value} =>
                     (add (span, name); walk value)
                 | Ast.BPat {pattern, value, span} =>
                     (names := (annotatedStart span, "") :: !names;
                      addPattern pattern;
                      walk value)
                 | Ast.BFun {body, ...} => walk body
                 | Ast.BGuard {pattern, value, fallback, span} =>
                     (names := (annotatedStart span, "") :: !names;
                      (case pattern of
                         SOME pattern => addPattern pattern
                       | NONE => ());
                      walk value;
                      walk fallback))
               bindings;
             walk body)
        | Ast.ECase (scrutinee, branches, _) =>
            (walk scrutinee;
             List.app
               (fn (pattern, guard, body) =>
                 (addPattern pattern;
                  (case guard of SOME condition => walk condition | NONE => ());
                  walk body))
               branches)
        | Ast.EIf (condition, thenBranch, elseBranch, _) =>
            (walk condition; walk thenBranch; walk elseBranch)
        | Ast.EBin (_, left, right, _) => (walk left; walk right)
        | Ast.ENeg (operand, _) => walk operand
        | Ast.ETry (operand, _) => walk operand
        | Ast.ETryElse (operand, (_, fallback), _) =>
            (walk operand; walk fallback)
        | Ast.ECall (_, arguments, _) => List.app walk arguments
        | Ast.ERecord (fields, _) => List.app (fn (_, value) => walk value) fields
        | Ast.ERecordUpdate (base, fields, _) =>
            (walk base; List.app (fn (_, value) => walk value) fields)
        | Ast.EField (_, base, _) => walk base
        | Ast.ETuple (values, _) => List.app walk values
        | Ast.ETupleIndex (_, base, _) => walk base
        | Ast.EBorrow (_, _, operand, _) => walk operand
        | _ => ()
    in
      List.app
        (fn declaration =>
          case declaration of
            Ast.DFun {name, params, result, body, ...} =>
              (List.app
                 (fn {name, annot, span} => add (span, name))
                 params;
               walk body)
          | Ast.DFunClause {params, body, ...} =>
              (List.app
                 (fn (pattern, _) =>
                   List.app
                     (fn name => add (Ast.patternSpan pattern, name))
                     (LspAst.patternNames pattern))
                 params;
               walk body)
          | _ => ())
        program;
      !names
    end

  fun positionAfterName entry (span : Diag.span, name) =
    let
      val start = #start span
      val line = Pos.line start
      val lineText = Source.lineText (#map entry, line)
      val width = String.size name
      fun search index =
        if width = 0 then NONE
        else if index + width > String.size lineText then NONE
        else if String.substring (lineText, index, width) = name then SOME index
        else search (index + 1)
      val found = search (Pos.column start - 1)
    in
      case found of
        SOME index =>
          obj
            [ ("line", int (line - 1))
            , ("character", int (byteColumnToCharacter (lineText, index + width + 1)))
            ]
      | NONE => lspPosition entry start
    end

  fun paramsEndOffset entry nameSpan limit =
    let
      val text = Source.text (#map entry)
      val size = String.size text
      val start = Pos.offset (#start nameSpan)
      val stop = Int.min (size, Pos.offset limit)
      fun findOpen index =
        if index >= stop then NONE
        else if String.sub (text, index) = #"(" then SOME index
        else findOpen (index + 1)
      fun matchClose index depth =
        if index >= size then NONE
        else
          let val character = String.sub (text, index) in
            if character = #"(" then matchClose (index + 1) (depth + 1)
            else if character = #")" then
              if depth = 1 then SOME (index + 1)
              else matchClose (index + 1) (depth - 1)
            else matchClose (index + 1) depth
          end
    in
      case findOpen start of
        NONE => NONE
      | SOME openIndex => matchClose openIndex 0
    end

  fun nameLookup names =
    let
      val size = Int.max (64, 2 * List.length names)
      val buckets = Array.array (size, [])
      fun hashKey (file, line, column) =
        let
          val modulus = Word.fromInt size
          val key =
            Word.mod
              (Word.fromInt file * 0w1000003 + Word.fromInt line, modulus)
        in
          Word.toInt
            (Word.mod (key * 0w1009 + Word.fromInt column, modulus))
        end
      fun insert (start, name) =
        let
          val index = hashKey start
          val bucket = Array.sub (buckets, index)
        in
          Array.update (buckets, index, (start, name) :: bucket)
        end
      val _ = List.app insert names
    in
      fn span =>
        let
          val start = annotatedStart span
          val bucket = Array.sub (buckets, hashKey start)
        in
          case List.find (fn (candidate, _) => candidate = start) bucket of
            SOME (_, name) => name
          | NONE => ""
        end
    end

  fun arenaMarkdown uri mode block =
    String.concatWith "\n"
      (ArenaReport.details
         ( fn (line, column) =>
             "[" ^ Int.toString line ^ ":" ^ Int.toString column ^ "](" ^ uri ^
             "#L" ^ Int.toString line ^ "," ^ Int.toString column ^ ")"
         , fn text => "**" ^ text ^ "**" )
         mode block)

  fun arenaHints state uri text startLine endLine =
    let
      val analysis = analysisFor state uri
      val source = Source.create text
      fun hint (block : ArenaReport.block) =
        let
          val line = Pos.line (#start (#span block))
          val column = Pos.column (#start (#span block))
          val lineText = Source.lineText (source, line)
        in
          if line - 1 < startLine orelse line - 1 > endLine then NONE
          else
            SOME
              (obj
                 [ ("position",
                     obj
                       [ ("line", int (line - 1))
                       , ("character",
                           int (byteColumnToCharacter (lineText, column + 5)))
                       ])
                 , ("label", str (ArenaReport.headline block))
                 , ("paddingLeft", bool true)
                 , ("tooltip",
                     obj
                       [ ("kind", str "markdown")
                       , ("value", str (arenaMarkdown uri (#mode analysis) block))
                       ])
                 ])
        end
    in
      List.mapPartial hint (#arenas analysis)
    end

  fun argumentHints state uri text checked entry startLine endLine =
    let
      val path = #path entry
      val fileId = #id entry
      val modules = indexFor state path
      val program = #1 (parsedOf state uri text)
      val lookup = LspCompletion.parameterLookupFor modules program (SOME checked)
      val constructors = LspTypes.dbOf modules program
      val seen = ref []
      val hints = ref []
      fun add (argument, info) =
        let
          val name = #name info
          val start = #start (Ast.exprSpan argument)
          val line = Pos.line start - 1
        in
          if name = "" orelse Pos.file start <> fileId then ()
          else if line < startLine orelse line > endLine then ()
          else
            let
              val position = lspPosition entry start
              val character =
                case member "character" position of
                  SOME value => intOf value
                | NONE => 0
              val key = (line, character, name)
            in
              if List.exists (fn candidate => candidate = key) (!seen) then ()
              else
                ( seen := key :: !seen
                ; hints :=
                    obj
                      [ ("position", position)
                      , ("label", str (name ^ ":"))
                      , ("kind", int 2)
                      , ("paddingRight", bool true)
                      ] :: !hints
                )
            end
        end
      fun walkBinding binding =
        case binding of
          Ast.BVal {value, ...} => walk value
        | Ast.BPat {value, ...} => walk value
        | Ast.BFun {body, ...} => walk body
        | Ast.BGuard {value, fallback, ...} =>
            (walk value; walk fallback)
      and walk expression =
        case expression of
          Ast.ECall (name, arguments, _) =>
            let
              val isConstructor =
                Option.isSome
                  (LspTypes.findConstructor constructors
                     (LspCompletion.baseName name))
            in
              if isConstructor then ()
              else
                (case lookup name of
                   SOME infos =>
                     if List.length infos = List.length arguments then
                       ListPair.app
                         (fn (argument, info) => add (argument, info))
                         (arguments, infos)
                     else ()
                 | NONE => ());
              List.app walk arguments
            end
        | Ast.ELet (bindings, body, _) =>
            (List.app walkBinding bindings; walk body)
        | Ast.EArena (bindings, body, _) =>
            (List.app walkBinding bindings; walk body)
        | Ast.ECase (scrutinee, branches, _) =>
            (walk scrutinee;
             List.app
               (fn (_, guard, body) =>
                 ((case guard of SOME condition => walk condition | NONE => ());
                  walk body))
               branches)
        | Ast.EIf (condition, thenBranch, elseBranch, _) =>
            (walk condition; walk thenBranch; walk elseBranch)
        | Ast.EBin (_, left, right, _) => (walk left; walk right)
        | Ast.ENeg (operand, _) => walk operand
        | Ast.ETry (operand, _) => walk operand
        | Ast.ETryElse (operand, (_, fallback), _) =>
            (walk operand; walk fallback)
        | Ast.ERecord (fields, _) =>
            List.app (fn (_, value) => walk value) fields
        | Ast.ERecordUpdate (base, fields, _) =>
            (walk base; List.app (fn (_, value) => walk value) fields)
        | Ast.EField (_, base, _) => walk base
        | Ast.ETuple (values, _) => List.app walk values
        | Ast.ETupleIndex (_, base, _) => walk base
        | Ast.EBorrow (_, _, operand, _) => walk operand
        | Ast.EFn (_, _, body, _) => walk body
        | _ => ()
    in
      List.app
        (fn declaration =>
          case declaration of
            Ast.DFun {body, ...} => walk body
          | Ast.DFunClause {body, ...} => walk body
          | _ => ())
        program;
      List.rev (!hints)
    end

  fun hintsFor state uri startLine _ endLine _ =
    let
      val path = uriToPath uri
      val empty = arr []
    in
      case checkedOf state uri of
        NONE => empty
      | SOME checked =>
          (case entryForFile (#sources checked) (fileIdOf checked path) of
             NONE => empty
           | SOME entry =>
               let
                 val fileId = fileIdOf checked path
                 val annotated = annotatedBindings (#program checked)
                 val names = bindingNames (#program checked)
                 val text =
                   case findDoc state uri of
                     SOME doc => #text doc
                   | NONE => getOpt (Driver.readFile path, "")
                 val namesContext = LspNames.contextOf (#program checked, text)
                 val seen = ref []
                 val nameOf = nameLookup names
                 fun add (span, ty) =
                   let val start = #start span in
                     if Pos.file start <> fileId then NONE
                     else if nameOf span = "" then NONE
                     else if List.exists (fn candidate => candidate = annotatedStart span) annotated then NONE
                     else if not (List.null (Types.freeVars ty)) then NONE
                     else
                       let
                         val line = Pos.line start - 1
                         val labelText = LspNames.typeText namesContext ty
                         val character =
                           case member "character" (positionAfterName entry (span, nameOf span)) of
                             SOME value => intOf value
                           | NONE => 0
                         val key = (line, character, labelText)
                       in
                         if line < startLine orelse line > endLine then NONE
                         else if List.exists (fn candidate => candidate = key) (!seen) then NONE
                         else
                           ( seen := key :: !seen
                           ; SOME
                               (obj
                                  [ ("position",
                                      obj [ ("line", int line), ("character", int character) ])
                                  , ("label", str (": " ^ labelText))
                                  , ("kind", int 1)
                                  , ("paddingLeft", bool false)
                                  ])
                           )
                       end
                   end

                  fun addReturn declaration =
                    case declaration of
                      Ast.DFun {name, nameSpan, result = NONE, span, ...} =>
                        if Pos.file (#start nameSpan) <> fileId then NONE
                        else
                          (case List.find
                                  (fn (candidate, _) => candidate = name)
                                  (#functions checked) of
                             NONE => NONE
                           | SOME (_, funSignature) =>
                               if not (List.null (Types.freeVars (#result funSignature)))
                               then NONE
                               else
                               (case paramsEndOffset entry nameSpan (#stop span) of
                                  NONE => NONE
                                | SOME offset =>
                                    let
                                      val (line, character) =
                                        positionOfOffset entry offset
                                      val line = line - 1
                                      val labelText =
                                        LspNames.typeText namesContext
                                          (#result funSignature)
                                      val key = (line, character, labelText)
                                    in
                                      if line < startLine orelse line > endLine then NONE
                                      else if List.exists
                                                (fn candidate => candidate = key)
                                                (!seen) then NONE
                                      else
                                        ( seen := key :: !seen
                                        ; SOME
                                            (obj
                                               [ ("position",
                                                   obj
                                                     [ ("line", int line)
                                                     , ("character", int character)
                                                     ])
                                               , ("label", str (": " ^ labelText))
                                               , ("kind", int 1)
                                               , ("paddingLeft", bool false)
                                               ])
                                        )
                                    end))
                    | _ => NONE
                  val raw = List.mapPartial add (#bindingTypes checked) @
                            List.mapPartial addReturn (#program checked) @
                            argumentHints state uri text checked entry
                              startLine endLine @
                            arenaHints state uri text startLine endLine
               in
                 arr raw
               end)
    end

  fun declarationHover (context, text, comments, program, word) markdown =
    let
      val signatureText =
        Option.map (fn value => LspNames.renderText (context, value))
          (case LspDocs.signatureByName (text, program, word) of
             SOME value => SOME value
           | NONE => LspDocs.constructorSignature program word)
      val doc =
        case LspDocs.docByNameWith (text, comments, program, word) of
          SOME value => SOME value
        | NONE => LspDocs.constructorDocWith (text, comments, program, word)
    in
      case signatureText of
        NONE => NONE
      | SOME value =>
          let
            val parts =
              ["```yack\n" ^ value ^ "\n```"] @
              (case doc of SOME body => [body] | NONE => [])
          in
            SOME
              (obj
                 [ ("contents",
                     obj
                       [ ("kind", str "markdown")
                       , ("value", str (String.concatWith "\n\n" parts))
                       ])
                 ])
          end
    end

  fun hoverAt state uri line0 character0 =
    let
      val path = uriToPath uri
      val document = findDoc state uri
      val text = case document of SOME doc => #text doc | NONE => ""
      val source = Source.create text
      val lineText = Source.lineText (source, line0 + 1)
      val index = characterToByteColumn (lineText, character0)
      val (qualifier, wordAtCursor) = qualifiedWordAt (lineText, index)

      val word =
        if wordAtCursor = "" then operatorWordAt (lineText, index)
        else wordAtCursor
      val modules = indexFor state path
      val (currentProgram, currentComments) = parsedOf state uri text
      val names = LspNames.contextOf (currentProgram, text)
      fun arenaHover () =
        if word <> "arena" then NONE
        else
          let val analysis = analysisFor state uri in
            case ArenaReport.at (#arenas analysis, line0 + 1, index + 1) of
              NONE => NONE
            | SOME block =>
                SOME
                  (obj
                     [ ("contents",
                         obj
                           [ ("kind", str "markdown")
                           , ("value", str (arenaMarkdown uri (#mode analysis) block))
                           ])
                     ])
          end
      fun borrowHover () =
        if word <> "borrow" then NONE
        else
          SOME
            (obj
               [ ("contents",
                   obj
                     [ ("kind", str "markdown")
                     , ("value",
                         str ("`borrow T` is a shared borrow: the callee reads `T` " ^
                              "without taking ownership, cannot store it, and the " ^
                              "caller keeps the value alive for the call."))
                     ])
               ])

      fun extHover () =
        let
          fun nameChar ch =
            Char.isAlphaNum ch orelse ch = #"_" orelse
            ch = #"." orelse ch = #"-"
          fun findOpen offset =
            if offset + 1 >= String.size lineText then NONE
            else if String.sub (lineText, offset) = #"[" andalso
                    String.sub (lineText, offset + 1) = #"%" then SOME (offset, 2)
            else if offset + 2 < String.size lineText andalso
                    String.sub (lineText, offset) = #"[" andalso
                    String.sub (lineText, offset + 1) = #"@" andalso
                    String.sub (lineText, offset + 2) = #"@" then SOME (offset, 3)
            else findOpen (offset + 1)
          fun nameStop offset =
            if offset >= String.size lineText orelse
               not (nameChar (String.sub (lineText, offset))) then offset
            else nameStop (offset + 1)
          fun closing (offset, depth, quoted, escaped) =
            if offset >= String.size lineText then NONE
            else
              let val ch = String.sub (lineText, offset) in
                if escaped then closing (offset + 1, depth, quoted, false)
                else if quoted andalso ch = #"\\" then
                  closing (offset + 1, depth, quoted, true)
                else if ch = #"\"" then
                  closing (offset + 1, depth, not quoted, false)
                else if quoted then closing (offset + 1, depth, quoted, false)
                else if ch = #"[" then closing (offset + 1, depth + 1, quoted, false)
                else if ch = #"]" then
                  if depth = 1 then SOME offset
                  else closing (offset + 1, depth - 1, quoted, false)
                else closing (offset + 1, depth, quoted, false)
              end
          fun hoverResult (doc, source) =
            let
              val code =
                case source of
                  NONE => ""
                | SOME text =>
                    let
                      val pieces = String.fields (fn ch => ch = #"\n") text
                      val count = List.length pieces
                      val shown =
                        String.concatWith "\n"
                          (List.take (pieces, Int.min (20, count)))
                      val suffix = if count > 20 then "\n…" else ""
                    in
                      "Source produced by the extension:\n\n```yack\n" ^
                      shown ^ suffix ^ "\n```"
                    end
              val value =
                case (doc, source) of
                  (SOME text, SOME _) => text ^ "\n\n" ^ code
                | (SOME text, NONE) => text
                | (NONE, SOME _) => code
                | (NONE, NONE) => ""
            in
              if value = "" then NONE
              else
                SOME
                  (obj
                     [ ("contents",
                         obj
                           [ ("kind", str "markdown")
                           , ("value", str value)
                           ])
                     ])
            end
        in
          case findOpen 0 of
            NONE => NONE
          | SOME (openAt, markerLength) =>
              if index < openAt then NONE
              else
                let
                  val beginName = openAt + markerLength
                  val stopName = nameStop beginName
                in
                  if stopName = beginName then NONE
                  else
                    case closing (stopName, 1, false, false) of
                      NONE => NONE
                    | SOME closeAt =>
                        if index > closeAt then NONE
                        else
                          let
                            val name =
                              String.substring (lineText, beginName,
                                                stopName - beginName)
                            val payload =
                              trim (String.substring (lineText, stopName,
                                                      closeAt - stopName))
                            val doc =
                              if index >= beginName andalso index <= stopName then
                                Ext.extensionDoc (Ext.contextFor (path, text), name)
                              else NONE
                            val startPosition =
                              { file = 0, line = line0 + 1,
                                column = beginName + 1, offset = 0,
                                synthetic = 0 }
                            val stopPosition =
                              { file = 0, line = line0 + 1,
                                column = closeAt + 2, offset = 0,
                                synthetic = 0 }
                          in
                            case Ext.hover
                                   (Ext.contextFor (path, text), name, payload,
                                    {start = startPosition, stop = stopPosition}) of
                              NONE =>
                                (case doc of
                                   SOME text => hoverResult (SOME text, NONE)
                                 | NONE => NONE)
                            | SOME source => hoverResult (doc, SOME source)
                          end
                end
        end
      fun current () =
        declarationHover
          (names, text, currentComments, currentProgram, word) (str "")

      fun generatedHover () =
        case generatedInfo state path uri text word of
          NONE => NONE
        | SOME info =>
            SOME
              (obj
                 [ ("contents",
                     obj
                       [ ("kind", str "markdown")
                       , ("value",
                           str ("```yack\n" ^
                                LspNames.renderText (names, #signatureText info) ^
                                "\n```\n\n" ^ #description info))
                       ])
                 ])
      fun moduleHover module =
        let
          val comments = LspDocs.commentsOf (#text module)
        in
          declarationHover
            (names, #text module, comments, #program module, word) (str "")
        end

      fun qualifiedModule () =
        case qualifier of
          NONE => NONE
        | SOME name =>
            (case List.find
                    (fn (candidate, _) => candidate = name)
                    (LspCompletion.importsFromText text) of
               SOME (_, key) =>
                 (case LspCompletion.moduleFor state path key of
                    SOME module => moduleHover module
                  | NONE => NONE)
             | NONE =>
                 (case List.find
                         (fn module =>
                           LspCompletion.moduleQualifier (#key module) = name)
                         modules of
                    SOME module => moduleHover module
                  | NONE => NONE))
      fun fromModules () =
        let
          fun loop remaining =
            case remaining of
              [] => NONE
            | module :: rest =>
                (case moduleHover module of
                   SOME answer => SOME answer
                 | NONE => loop rest)
        in
          loop modules
        end
      fun declaration () =
        case qualifier of
          SOME _ => qualifiedModule ()
        | NONE =>
            (case current () of
               SOME answer => SOME answer
             | NONE => fromModules ())

      fun builtin () =
        case qualifier of
          SOME _ => NONE
        | NONE =>
            let
              val checked =
                case checkedOf state uri of
                  SOME info => SOME info
                | NONE => lastCheckedOf state uri
            in
              case checked of
                NONE => NONE
              | SOME info =>
                  (case LspCompletion.signatureIndex (SOME info) word of
                     NONE => NONE
                   | SOME (_, sigInfo) =>
                       SOME
                         (obj
                            [ ("contents",
                                obj
                                  [ ("kind", str "markdown")
                                  , ("value",
                                      str
                                        ("```yack\\n" ^
                                         LspNames.renderText
                                           (names,
                                            LspCompletion.checkedSignatureText
                                              names sigInfo) ^
                                         "\\n```"))
                                  ])
                            ]))
            end

      fun tryHover () =
        let
          val line = line0 + 1
          val column = index + 1
          val onQuestion =
            index < String.size lineText andalso
            String.sub (lineText, index) = #"?"
          val found = ref NONE
          fun atQuestion span =
            Pos.line (#stop span) = line andalso
            Pos.column (#stop span) = column + 1
          fun record (name, shape, span) =
            case (!found, name, shape) of
              (NONE, SOME name, SOME shape) =>
                if atQuestion span then found := SOME (name, shape) else ()
            | _ => ()
          fun walkBindings (name, shape) bindings =
            List.app
              (fn binding =>
                 case binding of
                   Ast.BVal {value, ...} => walkExpr (name, shape) value
                 | Ast.BPat {value, ...} => walkExpr (name, shape) value
                 | Ast.BFun {name = inner, result, body, ...} =>
                     walkExpr (SOME inner, TrySugar.shapeOf result) body
                 | Ast.BGuard {value, fallback, ...} =>
                     (walkExpr (name, shape) value
                     ; walkExpr (name, shape) fallback))
              bindings
          and walkExpr (name, shape) expression =
            case expression of
              Ast.EClosure _ => ()
            | Ast.EInt _ => ()
            | Ast.ENat _ => ()
            | Ast.EFloat _ => ()
            | Ast.EString _ => ()
            | Ast.EExt _ => ()
            | Ast.EInterp (parts, _) =>
                List.app
                  (fn part =>
                    case part of
                      Ast.IText _ => ()
                    | Ast.IExpr expression =>
                        walkExpr (name, shape) expression)
                  parts
            | Ast.EBool _ => ()
            | Ast.EUnit _ => ()
            | Ast.EVar _ => ()
            | Ast.EExtern _ => ()
            | Ast.ETry (operand, span) =>
                (record (name, shape, span)
                ; walkExpr (name, shape) operand)
            | Ast.ETryElse (operand, (_, fallback), span) =>
                (record (name, shape, span)
                ; walkExpr (name, shape) operand
                ; walkExpr (name, shape) fallback)
            | Ast.ECall (_, arguments, _) =>
                List.app (walkExpr (name, shape)) arguments
            | Ast.EBin (_, left, right, _) =>
                (walkExpr (name, shape) left
                ; walkExpr (name, shape) right)
            | Ast.ENeg (operand, _) => walkExpr (name, shape) operand
            | Ast.EIf (condition, thenBranch, elseBranch, _) =>
                (walkExpr (name, shape) condition
                ; walkExpr (name, shape) thenBranch
                ; walkExpr (name, shape) elseBranch)
            | Ast.ELet (bindings, body, _) =>
                (walkBindings (name, shape) bindings
                ; walkExpr (name, shape) body)
            | Ast.EArena (bindings, body, _) =>
                (walkBindings (name, shape) bindings
                ; walkExpr (name, shape) body)
            | Ast.ERecord (fields, _) =>
                List.app (fn (_, value) => walkExpr (name, shape) value) fields
            | Ast.ERecordUpdate (base, fields, _) =>
                ( walkExpr (name, shape) base
                ; List.app (fn (_, value) => walkExpr (name, shape) value) fields
                )
            | Ast.EField (_, base, _) => walkExpr (name, shape) base
            | Ast.ETuple (values, _) =>
                List.app (walkExpr (name, shape)) values
            | Ast.ETupleIndex (_, base, _) => walkExpr (name, shape) base
            | Ast.ECase (scrutinee, branches, _) =>
                (walkExpr (name, shape) scrutinee
                ; List.app
                    (fn (_, guard, body) =>
                       ((case guard of
                           SOME condition => walkExpr (name, shape) condition
                         | NONE => ())
                       ; walkExpr (name, shape) body))
                    branches)
            | Ast.EBorrow (_, _, operand, _) => walkExpr (name, shape) operand
            | Ast.EFn (_, result, body, _) =>

                walkExpr (NONE, TrySugar.shapeOf result) body
          fun walkDecl declaration =
            case declaration of
              Ast.DFun {name, result, body, ...} =>
                walkExpr (SOME name, TrySugar.shapeOf result) body
            | Ast.DFunClause {name, result, body, ...} =>
                walkExpr (SOME name, TrySugar.shapeOf result) body
            | _ => ()
          val _ = List.app walkDecl currentProgram
        in
          if not onQuestion then NONE
          else
            case !found of
              NONE => NONE
            | SOME (name, shape) =>
                let
                  val failure =
                    case shape of
                      TrySugar.ResultShape => "Error e"
                    | TrySugar.OptionShape => "None"
                    | TrySugar.ModuleShape path =>
                        (if path = "" then "" else path ^ ".") ^
                        "try_error (e)"
                in
                  SOME
                    (obj
                       [ ("contents",
                           obj
                             [ ("kind", str "markdown")
                             , ("value",
                                 str
                                   ("returns `" ^ failure ^ "` from `" ^
                                    name ^ "` on failure"))
                             ])
                       ])
                end
        end
    in
      case extHover () of
        SOME answer => answer
      | NONE =>
      if word = "" then
        (case tryHover () of
           SOME answer => answer
         | NONE => jsonNull)
      else
        case arenaHover () of
          SOME answer => answer
        | NONE =>
        case borrowHover () of
          SOME answer => answer
        | NONE =>
        case generatedHover () of
          SOME answer => answer
        | NONE =>
        case declaration () of
          SOME answer => answer
        | NONE =>
        case builtin () of
          SOME answer => answer
        | NONE =>
            (case checkedOf state uri of
                    NONE => jsonNull
                  | SOME checked =>
                      let
                        val fileId = fileIdOf checked path
                        val entry =
                          case entryForFile (#sources checked) fileId of
                            SOME entry => entry
                          | NONE => raise Fail "no source for the current file"
                        val line = line0 + 1
                        val column = index + 1
                        fun width span =
                          Pos.offset (#stop span) - Pos.offset (#start span)
                        fun candidates pairs =
                          List.mapPartial
                            (fn (span, ty) =>
                              if Pos.file (#start span) = fileId andalso
                                 spanContains span (line, column)
                              then SOME (span, ty) else NONE)
                            pairs
                        val found =
                          case candidates (#bindingTypes checked) @
                               candidates (#expressionTypes checked) of
                            [] => NONE
                          | values =>
                              SOME (List.foldl
                                (fn ((span, ty), best as (bestSpan, _)) =>
                                  if width span < width bestSpan then (span, ty) else best)
                                (hd values) (tl values))
                      in
                        case found of
                          NONE => jsonNull
                        | SOME (span, ty) =>
                            obj
                              [ ("contents",
                                  obj
                                    [ ("kind", str "markdown")
                                    , ("value",
                                        str ("```yack\n" ^
                                             LspNames.typeText names ty ^ "\n```"))
                                    ])
                              , ("range", lspRange entry span)
                              ]
                      end)
    end

end
