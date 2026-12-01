structure Ext =
struct
  val maxDepth = 8
  val maxBuilds = 16
  val defaultTimeoutMs = 10000

  fun extensionProcessActive () =
    OS.Process.getEnv "YACK_EXT_ACTIVE" <> NONE

  val extensionBuildCount = ref 0

  type context =
    { file : string
    , dir : string
    , root : string
    , manifest : string option
    , source : string
    , registerSource : string * string -> int
    , timeoutMs : int
    }

  type generated =
    { name : string
    , extension : string
    , payload : string
    , target : string option
    , span : Diag.span
    }

  type result =
    { program : Ast.program
    , diagnostics : Diag.t list
    , generated : generated list
    }

  fun noExpansion program =
    { program = program, diagnostics = [], generated = [] }

  fun defaultContext () =
    { file = "<prelude>", dir = ".", root = ".", manifest = NONE,
      source = "", registerSource = fn _ => 0,
      timeoutMs = defaultTimeoutMs }

  fun trim text =
    let
      val size = String.size text
      fun left index =
        if index < size andalso Char.isSpace (String.sub (text, index))
        then left (index + 1) else index
      fun right index =
        if index >= 0 andalso Char.isSpace (String.sub (text, index))
        then right (index - 1) else index
      val first = left 0
      val last = right (size - 1)
    in
      if last < first then ""
      else String.substring (text, first, last - first + 1)
    end

  fun quote text =
    let
      fun escaped ch =
        case ch of
          #"\\" => "\\\\"
        | #"\"" => "\\\""
        | #"\n" => "\\n"
        | #"\r" => "\\r"
        | #"\t" => "\\t"
        | _ => String.str ch
    in
      "\"" ^ String.concat (List.map escaped (String.explode text)) ^ "\""
    end

  fun lines text =
    let
      val parts = String.fields (fn ch => ch = #"\n") text
    in
      List.map trim (List.take (parts, Int.min (20, List.length parts)))
    end

  fun error code message span notes hints =
    Diag.error (code, message, span, notes, hints)

  fun validName name =
    String.size name > 0 andalso
    List.all
      (fn ch =>
        Char.isAlphaNum ch orelse ch = #"_" orelse ch = #"." orelse
        ch = #"-")
      (String.explode name)

  fun readExtensions manifest =
    case manifest of
      NONE => []
    | SOME path =>
        (case DriverIo.readFile path of
           NONE => []
         | SOME contents =>
             let
               val found = ref []
               val section = ref ""
               fun parseLine line =
                 let val line = trim line in
                   if line = "" orelse String.isPrefix "#" line then ()
                   else if String.isPrefix "[" line andalso
                           String.isSuffix "]" line then
                     section :=
                       String.substring (line, 1, String.size line - 2)
                   else if !section = "extensions" then
                     case String.fields (fn ch => ch = #"=") line of
                       [] => ()
                     | key :: rest =>
                         let
                           val value = trim (String.concatWith "=" rest)
                           val path =
                             if String.size value >= 2 andalso
                                String.sub (value, 0) = #"\"" andalso
                                String.sub (value, String.size value - 1) = #"\""
                             then String.substring (value, 1, String.size value - 2)
                             else value
                         in
                           if path = "" then ()
                           else found := (trim key, path) :: !found
                         end
                   else ()
                 end
               val _ = List.app parseLine
                 (String.fields (fn ch => ch = #"\n") contents)
             in
               List.rev (!found)
             end)

  fun findManifest start =
    let
      fun absolute path =
        if OS.Path.isAbsolute path then path
        else OS.Path.concat (OS.FileSys.getDir (), path)
      fun parent path =
        let val parent = OS.Path.dir path in
          if parent = path then path else parent
        end
      fun loop dir =
        let val candidate = OS.Path.concat (dir, "yack.toml") in
          if OS.FileSys.access (candidate, [OS.FileSys.A_READ]) then SOME candidate
          else
            let val next = parent dir in
              if next = dir then NONE else loop next
            end
        end
      val start =
        if OS.FileSys.isDir start handle _ => false then start
        else OS.Path.dir start
    in loop (OS.Path.mkCanonical (absolute start) handle _ => absolute start) end

  fun importPath line =
    let
      val trimmed = trim line
    in
      if String.isPrefix "import " trimmed then
        let
          val rest = String.extract (trimmed, 7, NONE)
          fun pathEnd index =
            if index >= String.size rest then index
            else
              let val ch = String.sub (rest, index) in
                if Char.isSpace ch orelse ch = #"." then index
                else pathEnd (index + 1)
              end
          val path = String.substring (rest, 0, pathEnd 0)
        in
          if path = "" then NONE else SOME path
        end
      else NONE
    end

  fun importsFromSource source =
    List.mapPartial importPath (String.fields (fn ch => ch = #"\n") source)

  fun declaredName line =
    let
      val trimmed = trim line
      fun after keyword =
        if String.isPrefix keyword trimmed then
          let
            val rest = String.extract (trimmed, String.size keyword, NONE)
            fun identChars (index, acc) =
              if index >= String.size rest then List.rev acc
              else
                let val ch = String.sub (rest, index) in
                  if Char.isAlphaNum ch orelse ch = #"_" orelse ch = #"'" then
                    identChars (index + 1, ch :: acc)
                  else List.rev acc
                end
            val name = implode (identChars (0, []))
          in if name = "" then NONE else SOME name end
        else NONE
    in
      case after "fun " of
        SOME name => SOME name
      | NONE => (case after "type " of
          SOME name => SOME name
        | NONE => after "datatype ")
    end

  fun declaredFromSource source =
    List.mapPartial declaredName (String.fields (fn ch => ch = #"\n") source)

  fun declarationName declaration =
    case declaration of
      Ast.DFun {name, ...} => SOME name
    | Ast.DFunClause {name, ...} => SOME name
    | Ast.DType {name, ...} => SOME name
    | Ast.DAlias {name, ...} => SOME name
    | Ast.DDatatype {name, ...} => SOME name
    | _ => NONE

  fun generatedName declaration =
    case declaration of
      Ast.DFun {name, ...} => SOME name
    | Ast.DFunClause {name, ...} => SOME name
    | _ => NONE

  fun addGenerated (entries, acc) =
    List.foldl
      (fn (entry, current) =>
        if List.exists (fn (existing : generated) => #name existing = #name entry)
             current
        then current else entry :: current)
      acc entries

  fun contextFor (path : string, source : string) : context =
    let
      val absolute =
        if OS.Path.isAbsolute path then path
        else OS.Path.concat (OS.FileSys.getDir (), path)
      val manifest = findManifest absolute
      val root =
        case manifest of SOME file => OS.Path.dir file | NONE => OS.Path.dir absolute
    in
      { file = absolute
      , dir = OS.Path.dir absolute
      , root = root
      , manifest = manifest
      , source = source
      , registerSource = fn _ => 0
      , timeoutMs = 2000
      }
    end

  fun resolvePath root path =
    if OS.Path.isAbsolute path then OS.Path.mkCanonical path
    else OS.Path.concat (root, path)

  fun cleanDocComment text =
    let
      val inner =
        if String.size text >= 4 andalso String.isPrefix "(*" text andalso
           String.isSuffix "*)" text
        then String.substring (text, 2, String.size text - 4)
        else text
      fun trimLine line =
        let val line = trim line in
          if String.isPrefix "* " line then trim (String.extract (line, 2, NONE))
          else if String.isPrefix "*" line then trim (String.extract (line, 1, NONE))
          else line
        end
      fun dropEmpty values =
        case values of "" :: rest => dropEmpty rest | _ => values
      val lines = List.map trimLine (String.fields (fn ch => ch = #"\n") inner)
      val lines = dropEmpty lines
      val lines = List.rev (dropEmpty (List.rev lines))
    in
      if null lines then NONE else SOME (String.concatWith "\n" lines)
    end

  fun extensionDocAt path =
    case DriverIo.readFile path of
      NONE => NONE
    | SOME source =>
        (case #comments (Lexer.lex source) of
           (_, text) :: _ => cleanDocComment text
         | [] => NONE)

  fun knownExtensions (context : context) =
    let
      val fromProject =
        List.map
          (fn (name, path) =>
            let val full = resolvePath (#root context) path in
              {name = name, path = full, doc = extensionDocAt full}
            end)
          (readExtensions (#manifest context))
      val projectNames = List.map (fn entry => #name entry) fromProject
      fun fromStdlib root =
        let
          val directory = OS.Path.concat (root, "ext")
        in
          case (SOME (OS.FileSys.openDir directory)) handle _ => NONE of
            NONE => []
          | SOME stream =>
              let
                fun loop acc =
                  case OS.FileSys.readDir stream of
                    NONE => List.rev acc
                  | SOME name =>
                      if not (String.isSuffix ".yack" name) then loop acc
                      else
                        let
                          val extensionName =
                            String.substring (name, 0, String.size name - 5)
                          val path = OS.Path.concat (directory, name)
                        in
                          if validName extensionName then
                            loop
                              ({name = extensionName, path = path,
                                doc = extensionDocAt path} :: acc)
                          else loop acc
                        end
                val found = loop [] handle _ => []
                val _ = OS.FileSys.closeDir stream handle _ => ()
              in
                found
              end
        end
      val fromStdlib =
        case StdlibRoot.find (#dir context) of
          NONE => []
        | SOME root => fromStdlib root
    in
      fromProject @
      List.filter
        (fn entry => not (List.exists (fn name => name = #name entry) projectNames))
        fromStdlib
    end

  fun findExtension (context : context, name) =
    if not (validName name) then NONE
    else
      let
        val fromProject =
          List.find (fn (candidate, _) => candidate = name)
                    (readExtensions (#manifest context))
      in
        case fromProject of
          SOME (_, path) => SOME (resolvePath (#root context) path)
        | NONE =>
            let
              val stdlib = StdlibRoot.find (#dir context)
            in
              case stdlib of
                NONE => NONE
              | SOME root =>
                  let
                    val candidate =
                      OS.Path.concat (OS.Path.concat (root, "ext"), name ^ ".yack")
                  in
                    if OS.FileSys.access (candidate, [OS.FileSys.A_READ])
                    then SOME candidate else NONE
                  end
            end
      end

  fun extensionDoc (context : context, name) =
    case findExtension (context, name) of
      NONE => NONE
    | SOME path => extensionDocAt path

  fun hash text =
    let
      val version = "yack 0.2.0 " ^ BuildInfo.commit
      val bytes = version ^ "\n" ^ text
      fun step (ch, value) =
        (Word32.xorb (value, Word32.fromInt (Char.ord ch)) *
                      Word32.fromInt 16777619)
    in
      StringCvt.padLeft #"0" 8
        (Word32.fmt StringCvt.HEX
          (List.foldl step (Word32.fromInt 18652613)
                      (String.explode bytes)))
    end

  fun ensureDir path =
    if OS.FileSys.isDir path handle _ => false then ()
    else
      let
        val parent = OS.Path.dir path
        val _ = if parent = path orelse parent = "" then ()
                else ensureDir parent
      in
        OS.FileSys.mkDir path handle _ => ()
      end

  fun cacheDirectory () =
    let
      val base =
        case OS.Process.getEnv "XDG_CACHE_HOME" of
          SOME value => if value = "" then NONE else SOME value
        | NONE => NONE
      val home =
        case base of
          SOME value => value
        | NONE =>
            (case OS.Process.getEnv "HOME" of
               SOME value => OS.Path.concat (value, ".cache")
             | NONE => OS.Path.concat ("/tmp", ".yack-cache"))
    in
      OS.Path.concat (OS.Path.concat (home, "yack"), "ext")
    end

  fun compilerBinary () =
    let
      val name = CommandLine.name ()
    in
      if OS.Path.isAbsolute name then name
      else if List.exists (fn ch => ch = #"/") (String.explode name) then
        OS.Path.concat (OS.FileSys.getDir (), name)
      else name
    end

  val tempCounter = ref 0

  fun sourceUsesExtensions source =
    List.exists
      (fn token =>
        case #kind token of
          Token.ExtPoint _ => true
        | Token.ExtAttr _ => true
        | _ => false)
      (#tokens (Lexer.lex source))

  type childResult =
    { out : string, err : string, status : int option, timedOut : bool }

  fun writeAll (fd, bytes, offset) =
    if offset >= Word8Vector.length bytes then ()
    else
      let
        val written =
          Posix.IO.writeVec
            (fd, Word8VectorSlice.subslice (Word8VectorSlice.full bytes, offset, NONE))
      in
        if written <= 0 then ()
        else writeAll (fd, bytes, offset + written)
      end
      handle _ => ()

  fun readSome fd =
    (case Byte.bytesToString (Posix.IO.readVec (fd, 65536)) of
       "" => NONE
     | text => SOME text)
    handle _ => SOME ""

  fun runChild (arguments : string list, input : string, timeoutMs : int)
      : childResult =
    let
      val {infd = inRead, outfd = inWrite} = Posix.IO.pipe ()
      val {infd = outRead, outfd = outWrite} = Posix.IO.pipe ()
      val {infd = errRead, outfd = errWrite} = Posix.IO.pipe ()
      val _ = Posix.IO.setfl (outRead, Posix.IO.O.nonblock)
      val _ = Posix.IO.setfl (errRead, Posix.IO.O.nonblock)
      val executable = List.hd arguments

      val realArguments =
        case arguments of _ :: rest => rest | [] => []
      val polyArguments =
        List.tabulate
          ( List.length realArguments
          , fn index => "YACK_POLY_ARG_" ^ Int.toString index ^ "=" ^
                        List.nth (realArguments, index)
          )

      val inherited =
        List.filter
          (fn entry =>
            let
              val key =
                case String.fields (fn ch => ch = #"=") entry of
                  first :: _ => first
                | [] => entry
            in
              not (String.isPrefix "YACK_POLY_ARG_" key) andalso
              key <> "YACK_POLY_ARGC" andalso key <> "YACK_EXT_ACTIVE"
            end)
          (Posix.ProcEnv.environ ())
      val childEnvironment =
        "YACK_EXT_ACTIVE=1" ::
        ("YACK_POLY_ARGC=" ^ Int.toString (List.length polyArguments)) ::
        polyArguments @ inherited
    in
      case Posix.Process.fork () of
        NONE =>
          ( Posix.IO.close inWrite
          ; Posix.IO.close outRead
          ; Posix.IO.close errRead
          ; Posix.IO.dup2 {old = inRead, new = Posix.FileSys.stdin}
          ; Posix.IO.dup2 {old = outWrite, new = Posix.FileSys.stdout}
          ; Posix.IO.dup2 {old = errWrite, new = Posix.FileSys.stderr}
          ; Posix.IO.close inRead
          ; Posix.IO.close outWrite
          ; Posix.IO.close errWrite
          ; (Posix.Process.exece (executable, arguments, childEnvironment)
             handle _ => Posix.Process.exit (Word8.fromInt 127))
          )
      | SOME pid =>
          let
            val _ = Posix.IO.close inRead
            val _ = Posix.IO.close outWrite
            val _ = Posix.IO.close errWrite
            val bytes = Byte.stringToBytes input
            val _ = writeAll (inWrite, bytes, 0)
            val _ = Posix.IO.close inWrite
            val deadline = Time.+ (Time.now (), Time.fromMilliseconds (LargeInt.fromInt timeoutMs))
            fun codeOf Posix.Process.W_EXITED = 0
              | codeOf (Posix.Process.W_EXITSTATUS value) = Word8.toInt value
              | codeOf _ = 130
            fun tryWait () =
              case Posix.Process.waitpid_nh (Posix.Process.W_CHILD pid, []) of
                NONE => NONE
              | SOME (_, value) => SOME (codeOf value)

            fun waitLoop status =
              if Time.>= (Time.now (), deadline) andalso status = NONE then
                let
                  val _ =
                    Posix.Process.kill
                      (Posix.Process.K_PROC pid, Posix.Signal.kill)
                  val (_, killed) =
                    Posix.Process.waitpid (Posix.Process.W_CHILD pid, [])
                in (codeOf killed, true) end
              else
                case status of
                  SOME value => (value, false)
                | NONE =>
                    ( Posix.Process.sleep (Time.fromMilliseconds 20)
                    ; waitLoop (tryWait ()) )
            fun drain fd =
              let
                fun loop acc =
                  case readSome fd of
                    NONE => String.concat (List.rev acc)
                  | SOME "" => String.concat (List.rev acc)
                  | SOME text => loop (text :: acc)
              in loop [] end
            val (finalStatus, timedOut) = waitLoop (tryWait ())
            val answer =
              { out = drain outRead
              , err = drain errRead
              , status = SOME finalStatus
              , timedOut = timedOut
              }
            val _ = Posix.IO.close outRead handle _ => ()
            val _ = Posix.IO.close errRead handle _ => ()
          in
            answer
          end
    end
    handle _ =>
      {out = "", err = "cannot start extension process", status = NONE,
       timedOut = false}

  fun buildExtension (context : context, name, sourcePath, source) =
    let
      val digest = hash source
      val cache = cacheDirectory ()
      val _ = ensureDir cache
      val binary = OS.Path.concat (cache, name ^ "-" ^ digest)
      val tempCounterValue = tempCounter
      val _ = tempCounter := !tempCounter + 1
      val temporary =
        OS.Path.concat
          ( cache
          , "." ^ name ^ "-" ^ digest ^ "-" ^
            LargeInt.toString (Time.toMilliseconds (Time.now ())) ^ "-" ^
            Int.toString (!tempCounterValue) ^ ".tmp"
          )
    in
      if OS.FileSys.access (binary, [OS.FileSys.A_READ]) then SOME binary
      else
        let
          val _ = extensionBuildCount := !extensionBuildCount + 1
          val request =
            [ compilerBinary (), "build", sourcePath, temporary, "--release" ]
          val status = runChild (request, "", 600000)
        in
          case status of
            {status = SOME 0, timedOut = false, ...} =>
              ( OS.FileSys.rename {old = temporary, new = binary}
                handle _ => ()
              ; if OS.FileSys.access (binary, [OS.FileSys.A_READ])
                then SOME binary else NONE
              )
          | _ =>
              ( OS.FileSys.remove temporary handle _ => ()
              ; NONE
              )
        end
    end
    handle _ => NONE

  fun cachedBinary (context : context, name) =
    case findExtension (context, name) of
      NONE => NONE
    | SOME sourcePath =>
        (case DriverIo.readFile sourcePath of
           NONE => NONE
         | SOME source =>
             if sourceUsesExtensions source orelse
                !extensionBuildCount >= maxBuilds then NONE
             else
               let
                 val binary =
                   OS.Path.concat (cacheDirectory (), name ^ "-" ^ hash source)
               in
                 if OS.FileSys.access (binary, [OS.FileSys.A_READ])
                 then SOME binary else NONE
               end)

  fun extensionNamesInSource source =
    let
      val size = String.size source
      fun at (index, text) =
        index + String.size text <= size andalso
        String.substring (source, index, String.size text) = text
      fun nameChar ch =
        Char.isAlphaNum ch orelse ch = #"_" orelse ch = #"." orelse ch = #"-"
      fun fromName (index, acc) =
        let
          fun advance position =
            if position < size andalso nameChar (String.sub (source, position))
            then advance (position + 1) else position
          val stop = advance index
          val acc =
            if stop = index then acc
            else String.substring (source, index, stop - index) :: acc
        in
          scan (stop, acc)
        end
      and scan (index, acc) =
        if index >= size then List.rev acc
        else if at (index, "[%") then fromName (index + 2, acc)
        else if at (index, "[@@") then fromName (index + 3, acc)
        else scan (index + 1, acc)
    in
      scan (0, [])
    end

  fun sourceSlice (context : context, span) =
    let
      val first = Pos.offset (#start span)
      val last = Pos.offset (#stop span)
      val size = String.size (#source context)
    in
      if first < 0 orelse last <= first orelse first >= size then ""
      else String.substring (#source context, first,
                             Int.min (last, size) - first)
    end

  fun typeList tys =
    Json.Array (List.map (fn ty => Json.String (Ast.tyToString ty)) tys)

  fun declJson (context : context, declaration) =
    case declaration of
      Ast.DType {name, fields, ...} =>
        Json.Object
          [ ("kind", Json.String "record")
          , ("name", Json.String name)
          , ("params", Json.Array [])
          , ("fields",
             Json.Array
               (List.map
                  (fn (field, ty) =>
                    Json.Object
                      [ ("name", Json.String field)
                      , ("type", Json.String (Ast.tyToString ty))
                      ])
                  fields))
          ]
    | Ast.DDatatype {name, params, constructors, ...} =>
        Json.Object
          [ ("kind", Json.String "datatype")
          , ("name", Json.String name)
          , ("params",
             typeList
               (List.map
                  (fn Ast.TypeParam (variable, equality) =>
                     Ast.TyVar (variable, equality)
                   | Ast.NatParam name => Ast.TyNatVar name)
                  params))
          , ("constructors",
             Json.Array
               (List.map
                  (fn (constructor, argument) =>
                    Json.Object
                      [ ("name", Json.String constructor)
                      , ("arg",
                         case argument of
                           NONE => Json.Null
                         | SOME ty => Json.String (Ast.tyToString ty))
                      ])
                  constructors))
          ]
    | Ast.DFun {name, ...} =>
        Json.Object
          [ ("kind", Json.String "fun")
          , ("name", Json.String name)
          , ("source", Json.String (sourceSlice (context, Ast.declSpan declaration)))
          ]
    | Ast.DFunClause {name, ...} =>
        Json.Object
          [ ("kind", Json.String "fun")
          , ("name", Json.String name)
          , ("source", Json.String (sourceSlice (context, Ast.declSpan declaration)))
          ]
    | _ => Json.Null

  fun requestFields (context, kind, name, payload, span, declaration) =
    let
      val pos = #start span
    in
      [ ("version", Json.Number "1")
      , ("kind", Json.String kind)
      , ("name", Json.String name)
      , ("payload", Json.String payload)
      , ("file", Json.String (#file context))
      , ("dir", Json.String (#dir context))
      , ("line", Json.Number (Int.toString (Pos.line pos)))
      , ("column", Json.Number (Int.toString (Pos.column pos)))
      , ("imports", Json.Array (List.map Json.String (importsFromSource (#source context))))
      , ("declared", Json.Array (List.map Json.String (declaredFromSource (#source context))))
      , ("decl",
         case declaration of
           NONE => Json.Null
         | SOME item => declJson (context, item))
      ]
    end

  fun requestJson (context, kind, name, payload, span, declaration) =
    Json.encode
      (Json.Object (requestFields (context, kind, name, payload, span, declaration)))

  fun completionRequestJson (context, name, prefix, cursor, span) =
    Json.encode
      (Json.Object
        (requestFields (context, "complete", name, prefix, span, NONE) @
         [ ("prefix", Json.String prefix)
         , ("cursor", Json.Number (Int.toString cursor))
         ]))

  fun virtualPath (context, name, span) =
    "<ext " ^ name ^ " @ " ^ (#file context) ^ ":" ^
    Int.toString (Pos.line (#start span)) ^ ">"

  fun reportParseError (context, name, span, output, sourcePath, diagnostics) =
    let
      val description =
        case diagnostics of
          [] => "unknown syntax error"
        | first :: _ =>
            #message first ^ " (line " ^
            Int.toString (Pos.line (#start (#span first))) ^ ", column " ^
            Int.toString (Pos.column (#start (#span first))) ^ ")"
    in
      error "E2018"
        ("extension `" ^ name ^ "` produced code that does not parse")
        span
        [description, "source from " ^ sourcePath, trim output]
        ["check the source returned by the extension"]
    end

  fun parseFailure (context, name, span, output, diagnostics) =
    { value = NONE
    , diagnostics =
        [ reportParseError (context, name, span, output,
                            virtualPath (context, name, span), diagnostics) ]
    }

  fun parseResponseExpression (context, name, span, output, fileId) =
    let
      val lexed = Lexer.lexIn (fileId, output)
      val tokens = #tokens lexed
      val state : ParserState.state =
        { tokens = Array.fromList tokens
        , count = List.length tokens
        , index = ref 0
        , diagnostics = ref []
        , allowArrowFun = ref true
        , stopAtWith = ref false
        }
      val expression =
        (SOME (ParserBody.parseExpr state)) handle ParserState.Abort => NONE
      val diagnostics =
        #diagnostics lexed @ !( #diagnostics state) @
        (if ParserState.atEnd state orelse
             (case expression of NONE => true | SOME _ => false) then []
         else
           [ error "E2002" "unexpected text after expression"
                    (#span (ParserState.current state)) [] [] ])
    in
      case expression of
        SOME value =>
          if null diagnostics then {value = SOME value, diagnostics = []}
          else parseFailure (context, name, span, output, diagnostics)
      | NONE => parseFailure (context, name, span, output, diagnostics)
    end

  fun parseResponseDeclarations (context, name, span, output, fileId) =
    let
      val lexed = Lexer.lexIn (fileId, output)
      val parsed = Parser.parse (#tokens lexed)
      val diagnostics = #diagnostics lexed @ #diagnostics parsed
    in
      if null diagnostics then
        {value = SOME (#program parsed), diagnostics = []}
      else parseFailure (context, name, span, output, diagnostics)
    end

  fun callExtension
        (context : context, kind, name, payload, span, declaration)
      : {value : string option, diagnostics : Diag.t list} =
    case findExtension (context, name) of
      NONE =>
        let
          val hint =
            "add to the project's yack.toml:\n[extensions]\n" ^ name ^
            " = \"path/to/" ^ name ^ ".yack\""
        in
          { value = NONE
          , diagnostics =
              [ error "E2016" ("unknown extension `" ^ name ^ "`") span
                       ["looked in yack.toml and lib/yack/ext/"] [hint] ]
          }
        end
    | SOME sourcePath =>
        if !extensionBuildCount >= maxBuilds then
          { value = NONE
          , diagnostics =
              [ error "E2017" "too many extension builds" span
                ["at most 16 extension binaries can be built per compiler process"] [] ]
          }
        else
          case DriverIo.readFile sourcePath of
            NONE =>
              { value = NONE
              , diagnostics =
                  [ error "E2017" ("cannot read extension source " ^ sourcePath)
                           span [] [] ]
              }
          | SOME source =>
              if sourceUsesExtensions source then
                { value = NONE
                , diagnostics =
                    [ error "E2017" "extensions cannot use extensions" span [] [] ]
                }
              else
                let
                  val answer =
                    case buildExtension (context, name, sourcePath, source) of
                      NONE =>
                        {out = "", err = "cannot build extension " ^ name,
                         status = NONE, timedOut = false}
                    | SOME binary =>
                        let

                          val timeoutMs =
                            case OS.Process.getEnv "YACK_EXT_TIMEOUT_MS" of
                              SOME text =>
                                (case Int.fromString text of
                                   SOME value => Int.max (1, value)
                                 | NONE => #timeoutMs context)
                            | NONE => #timeoutMs context
                        in
                          runChild
                            ( [binary],
                              requestJson (context, kind, name, payload, span,
                                           declaration),
                              timeoutMs )
                        end
                in
          if #timedOut answer then
            { value = NONE
            , diagnostics =
                [ error "E2017"
                    ("extension `" ^ name ^ "` timed out") span
                    (lines (#err answer)) ["the extension did not answer in time"] ]
            }
          else if #status answer <> SOME 0 then
            { value = NONE
            , diagnostics =
                [ error "E2017"
                    ("extension `" ^ name ^ "` failed") span
                    (lines (#err answer)) [] ]
            }
          else
            (case Json.tryParse (#out answer) of
               NONE =>
                 { value = NONE
                 , diagnostics =
                     [ error "E2017"
                         ("extension `" ^ name ^
                          "` did not answer with valid JSON") span
                         (lines (#out answer) @ lines (#err answer)) [] ]
                 }
             | SOME response =>
                 (case Json.stringField "error" response of
                    SOME message =>
                      let
                        val notes =
                          case Json.stringField "hint" response of
                            SOME hint => [hint]
                          | NONE => []
                      in
                        { value = NONE
                        , diagnostics = [error "E2017" message span notes []] }
                      end
                  | NONE =>
                      (case Json.stringField "ok" response of
                         SOME source => {value = SOME source, diagnostics = []}
                       | NONE =>
                           { value = NONE
                           , diagnostics =
                               [ error "E2017"
                                   ("extension `" ^ name ^
                                    "` answered without `ok` or `error`")
                                   span [] [] ]
                           })))
        end

  fun hover (context : context, name, payload, span) : string option =
    if extensionProcessActive () then NONE
    else
      case findExtension (context, name) of
        NONE => NONE
      | SOME sourcePath =>
          (case DriverIo.readFile sourcePath of
             NONE => NONE
           | SOME source =>
               if sourceUsesExtensions source orelse
                  !extensionBuildCount >= maxBuilds then NONE
               else
                 case buildExtension (context, name, sourcePath, source) of
                   NONE => NONE
                 | SOME binary =>
                     let
                       val answer =
                         runChild
                           ( [binary]
                           , requestJson (context, "expr", name, payload,
                                          span, NONE)
                           , #timeoutMs context )
                     in
                       if #status answer <> SOME 0 orelse #timedOut answer then NONE
                       else
                         case Json.tryParse (#out answer) of
                           SOME response => Json.stringField "ok" response
                         | NONE => NONE
                     end)

  type completion = {label : string, insert : string, detail : string}

  fun complete (context : context, name, prefix, cursor, span) : completion list =
    if extensionProcessActive () then []
    else
      case findExtension (context, name) of
        NONE => []
      | SOME sourcePath =>
          (case DriverIo.readFile sourcePath of
             NONE => []
           | SOME source =>
               if sourceUsesExtensions source orelse
                  !extensionBuildCount >= maxBuilds then []
               else
                 let
                   val binary =
                     OS.Path.concat (cacheDirectory (), name ^ "-" ^ hash source)
                 in
                   if not (OS.FileSys.access (binary, [OS.FileSys.A_READ])) then []
                   else
                     let
                       val answer =
                         runChild
                           ( [binary]
                           , completionRequestJson (context, name, prefix,
                                                    cursor, span)
                           , #timeoutMs context )
                       fun parseItem value =
                         case ( Json.stringField "label" value
                              , Json.stringField "insert" value
                              , Json.stringField "detail" value ) of
                           (SOME label, SOME insert, SOME detail) =>
                             SOME {label = label, insert = insert, detail = detail}
                         | _ => NONE
                     in
                       if #status answer <> SOME 0 orelse #timedOut answer then []
                       else
                         case Json.tryParse (#out answer) of
                           SOME response =>
                             (case Json.arrayField "items" response of
                                SOME values => List.mapPartial parseItem values
                              | NONE => [])
                         | NONE => []
                     end
                 end)

  fun tooDeep span =
    error "E2017" "extension expansion depth exceeded" span
      ["an extension response contained another extension beyond depth 8"]
      []

  fun expandExpr (context : context, depth) expression =
    case expression of

      Ast.EClosure _ => (expression, [])
    | Ast.EExt (name, payload, span) =>
        if extensionProcessActive () then
          (expression,
           [error "E2017" "extensions cannot use extensions" span [] []])
        else if depth >= maxDepth then (Ast.EUnit span, [tooDeep span])
        else
          let
            val answer =
              callExtension (context, "expr", name, payload, span, NONE)
          in
            case #value answer of
              NONE => (Ast.EUnit span, #diagnostics answer)
            | SOME source =>
                let
                  val fileId =
                    #registerSource context
                      (virtualPath (context, name, span), source)
                in
                  case parseResponseExpression (context, name, span, source,
                                                fileId) of
                    {value = NONE, diagnostics} => (Ast.EUnit span, diagnostics)
                  | {value = SOME inner, diagnostics} =>
                      let val expanded = expandExpr (context, depth + 1) inner
                      in (#1 expanded, diagnostics @ #2 expanded)
                      end
                end
          end
    | Ast.EInt _ => (expression, [])
    | Ast.ENat _ => (expression, [])
    | Ast.EFloat _ => (expression, [])
    | Ast.EString _ => (expression, [])
    | Ast.EBool _ => (expression, [])
    | Ast.EUnit _ => (expression, [])
    | Ast.EVar _ => (expression, [])
    | Ast.EExtern _ => (expression, [])
    | Ast.EInterp (parts, span) =>
        let
          fun part item =
            case item of
              Ast.IText _ => (item, [])
            | Ast.IExpr inner =>
                let val (value, diagnostics) = expandExpr (context, depth) inner
                in (Ast.IExpr value, diagnostics)
                end
          val expanded = List.map part parts
        in
          (Ast.EInterp (List.map #1 expanded, span),
           List.concat (List.map #2 expanded))
        end
    | Ast.ECall (name, arguments, span) =>
        let val expanded = List.map (expandExpr (context, depth)) arguments
        in (Ast.ECall (name, List.map #1 expanded, span),
            List.concat (List.map #2 expanded))
        end
    | Ast.EBin (operator, left, right, span) =>
        let
          val l = expandExpr (context, depth) left
          val r = expandExpr (context, depth) right
        in (Ast.EBin (operator, #1 l, #1 r, span), #2 l @ #2 r)
        end
    | Ast.ENeg (operand, span) =>
        let val value = expandExpr (context, depth) operand
        in (Ast.ENeg (#1 value, span), #2 value)
        end
    | Ast.EIf (condition, yes, no, span) =>
        let
          val c = expandExpr (context, depth) condition
          val y = expandExpr (context, depth) yes
          val n = expandExpr (context, depth) no
        in (Ast.EIf (#1 c, #1 y, #1 n, span), #2 c @ #2 y @ #2 n)
        end
    | Ast.ELet (bindings, body, span) =>
        let
          val expandedBindings = List.map (expandBinding (context, depth)) bindings
          val expandedBody = expandExpr (context, depth) body
        in
          ( Ast.ELet (List.map #1 expandedBindings, #1 expandedBody, span)
          , List.concat (List.map #2 expandedBindings) @ #2 expandedBody
          )
        end
    | Ast.EArena (bindings, body, span) =>
        let
          val expandedBindings = List.map (expandBinding (context, depth)) bindings
          val expandedBody = expandExpr (context, depth) body
        in
          ( Ast.EArena (List.map #1 expandedBindings, #1 expandedBody, span)
          , List.concat (List.map #2 expandedBindings) @ #2 expandedBody
          )
        end
    | Ast.ERecord (fields, span) =>
        let
          val expanded =
            List.map (fn (name, value) =>
                      let val result = expandExpr (context, depth) value
                      in ((name, #1 result), #2 result) end) fields
        in (Ast.ERecord (List.map #1 expanded, span),
            List.concat (List.map #2 expanded))
        end
    | Ast.ERecordUpdate (base, fields, span) =>
        let
          val expandedBase = expandExpr (context, depth) base
          val expandedFields =
            List.map (fn (name, value) =>
                      let val result = expandExpr (context, depth) value
                      in ((name, #1 result), #2 result) end) fields
        in
          ( Ast.ERecordUpdate
              (#1 expandedBase, List.map #1 expandedFields, span)
          , #2 expandedBase @ List.concat (List.map #2 expandedFields)
          )
        end
    | Ast.EField (name, base, span) =>
        let val value = expandExpr (context, depth) base
        in (Ast.EField (name, #1 value, span), #2 value)
        end
    | Ast.ETuple (values, span) =>
        let val expanded = List.map (expandExpr (context, depth)) values
        in (Ast.ETuple (List.map #1 expanded, span),
            List.concat (List.map #2 expanded))
        end
    | Ast.ETupleIndex (index, base, span) =>
        let val value = expandExpr (context, depth) base
        in (Ast.ETupleIndex (index, #1 value, span), #2 value)
        end
    | Ast.ECase (scrutinee, branches, span) =>
        let
          val s = expandExpr (context, depth) scrutinee
          fun branch (pattern, guard, body) =
            let
              val g = case guard of NONE => (NONE, [])
                      | SOME value =>
                          let val result = expandExpr (context, depth) value
                          in (SOME (#1 result), #2 result) end
              val b = expandExpr (context, depth) body
            in
              ((pattern, #1 g, #1 b), #2 g @ #2 b)
            end
          val expandedBranches = List.map branch branches
        in
          ( Ast.ECase (#1 s, List.map #1 expandedBranches, span)
          , #2 s @ List.concat (List.map #2 expandedBranches)
          )
        end
    | Ast.ETry (operand, span) =>
        let val value = expandExpr (context, depth) operand
        in (Ast.ETry (#1 value, span), #2 value)
        end
    | Ast.ETryElse (operand, (name, fallback), span) =>
        let
          val operandValue = expandExpr (context, depth) operand
          val fallbackValue = expandExpr (context, depth) fallback
        in
          ( Ast.ETryElse (#1 operandValue, (name, #1 fallbackValue), span)
          , #2 operandValue @ #2 fallbackValue
          )
        end
    | Ast.EBorrow (mutable, ampersand, operand, span) =>
        let val value = expandExpr (context, depth) operand
        in (Ast.EBorrow (mutable, ampersand, #1 value, span), #2 value)
        end
    | Ast.EFn (params, result, body, span) =>
        let val value = expandExpr (context, depth) body
        in (Ast.EFn (params, result, #1 value, span), #2 value)
        end

  and expandBinding (context : context, depth) binding =
    case binding of
      Ast.BVal {name, annot, value, span} =>
        let val result = expandExpr (context, depth) value
        in (Ast.BVal {name = name, annot = annot, value = #1 result,
                      span = span}, #2 result)
        end
    | Ast.BPat {pattern, value, span} =>
        let val result = expandExpr (context, depth) value
        in (Ast.BPat {pattern = pattern, value = #1 result, span = span},
            #2 result)
        end
    | Ast.BFun {name, nameSpan, params, result, body, span} =>
        let val expanded = expandExpr (context, depth) body
        in (Ast.BFun {name = name, nameSpan = nameSpan, params = params,
                      result = result, body = #1 expanded, span = span},
            #2 expanded)
        end
    | Ast.BGuard {pattern, value, fallback, span} =>
        let
          val v = expandExpr (context, depth) value
          val f = expandExpr (context, depth) fallback
        in
          ( Ast.BGuard {pattern = pattern, value = #1 v,
                        fallback = #1 f, span = span}
          , #2 v @ #2 f
          )
        end

  and expandAttribute (context : context, depth, declaration,
                       name, payload, span) =
    if extensionProcessActive () then
      ([], [error "E2017" "extensions cannot use extensions" span [] []], [])
    else if depth >= maxDepth then ([], [tooDeep span], [])
    else
      let
        val answer =
          callExtension (context, "decl", name, payload, span,
                         SOME declaration)
      in
        case #value answer of
          NONE => ([], #diagnostics answer, [])
        | SOME source =>
            let
              val fileId =
                #registerSource context (virtualPath (context, name, span),
                                         source)
            in
              case parseResponseDeclarations (context, name, span, source,
                                              fileId) of
                {value = NONE, diagnostics} => ([], diagnostics, [])
              | {value = SOME added, diagnostics} =>
                  let
                    val expanded = expandProgram (context, depth + 1) added
                    val provenance =
                      List.map
                        (fn generated =>
                          { name = generated
                          , extension = name
                          , payload = payload
                          , target = declarationName declaration
                          , span = span
                          })
                        (List.mapPartial generatedName added)
                  in
                    ( #program expanded
                    , diagnostics @ #diagnostics expanded
                    , addGenerated (provenance, #generated expanded) )
                  end
            end
      end

  and expandDecl (context : context, depth) declaration =
    case declaration of
      Ast.DFun {name, nameSpan, params, result, recursive, body, span,
                attributes} =>
        let
          val expandedBody = expandExpr (context, depth) body
          val generated =
            List.map (fn (attributeName, payload, attributeSpan) =>
                      expandAttribute (context, depth, declaration,
                                       attributeName, payload, attributeSpan))
                     attributes
        in
          ( Ast.DFun {name = name, nameSpan = nameSpan, params = params,
                      result = result, recursive = recursive,
                      body = #1 expandedBody, span = span,
                      attributes = attributes}
            :: List.concat (List.map #1 generated)
          , #2 expandedBody @ List.concat (List.map #2 generated)
          , List.concat (List.map #3 generated)
          )
        end
    | Ast.DFunClause {name, nameSpan, params, result, recursive, body, span,
                      attributes} =>
        let
          val expandedBody = expandExpr (context, depth) body
          val generated =
            List.map (fn (attributeName, payload, attributeSpan) =>
                      expandAttribute (context, depth, declaration,
                                       attributeName, payload, attributeSpan))
                     attributes
        in
          ( Ast.DFunClause {name = name, nameSpan = nameSpan, params = params,
                            result = result, recursive = recursive,
                            body = #1 expandedBody, span = span,
                            attributes = attributes}
            :: List.concat (List.map #1 generated)
          , #2 expandedBody @ List.concat (List.map #2 generated)
          , List.concat (List.map #3 generated)
          )
        end
    | Ast.DType {name, declared, fields, span, attributes} =>
        let
          val generated =
            List.map (fn (attributeName, payload, attributeSpan) =>
                      expandAttribute (context, depth, declaration,
                                       attributeName, payload, attributeSpan))
                     attributes
        in
          ( Ast.DType {name = name, declared = declared, fields = fields,
                       span = span, attributes = attributes}
            :: List.concat (List.map #1 generated)
          , List.concat (List.map #2 generated)
          , List.concat (List.map #3 generated)
          )
        end
    | Ast.DDatatype {name, params, declared, constructors, span, attributes} =>
        let
          val generated =
            List.map (fn (attributeName, payload, attributeSpan) =>
                      expandAttribute (context, depth, declaration,
                                       attributeName, payload, attributeSpan))
                     attributes
        in
          ( Ast.DDatatype {name = name, params = params, declared = declared,
                           constructors = constructors, span = span,
                           attributes = attributes}
            :: List.concat (List.map #1 generated)
          , List.concat (List.map #2 generated)
          , List.concat (List.map #3 generated)
          )
        end
    | declaration => ([declaration], [], [])

  and expandProgram (context : context, depth) program =
    let
      val expanded = List.map (expandDecl (context, depth)) program
    in
      { program = List.concat (List.map #1 expanded)
      , diagnostics = List.concat (List.map #2 expanded)
      , generated = List.concat (List.map #3 expanded)
      }
    end

  fun expand (context : context) (program : Ast.program) : result =
    expandProgram (context, 0) program

  fun expandCached (context : context) (program : Ast.program) : result =
    if extensionProcessActive () then noExpansion program
    else
      let
        val names = extensionNamesInSource (#source context)
      in
        if List.all (fn name => Option.isSome (cachedBinary (context, name))) names
        then expand context program
        else noExpansion program
      end
end
