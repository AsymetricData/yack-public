structure DriverBuild =
struct
  open DriverCommands
  open DriverUi
  open DriverProcess
  open DriverIo
  open DriverLoad

  fun shellWord text =
    if List.all
         (fn ch =>
           Char.isAlphaNum ch orelse ch = #"." orelse ch = #"_" orelse
           ch = #"+" orelse ch = #"-" orelse ch = #"=")
         (String.explode text)
    then text
    else shellQuote text

  fun pathExists path = OS.FileSys.access (path, []) handle _ => false

  fun mkdirAll path =
    if pathExists path then true
    else
      let val parent = OS.Path.dir path in
        if parent = path then false
        else if mkdirAll parent then
          (OS.FileSys.mkDir path; true) handle _ => false
        else false
      end

  fun cacheRoot () =
    case OS.Process.getEnv "YACK_CACHE" of
      SOME dir => SOME dir
    | NONE =>
        (case OS.Process.getEnv "XDG_CACHE_HOME" of
           SOME dir => SOME (OS.Path.concat (dir, "yack"))
         | NONE =>
             (case OS.Process.getEnv "HOME" of
                SOME home =>
                  SOME (OS.Path.concat
                          (OS.Path.concat (home, ".cache"), "yack"))
              | NONE => NONE))

  fun fileStamp path =
    Real.toString (Time.toReal (OS.FileSys.modTime path)) handle _ => "0"

  fun hashText text =
    let
      fun loop (index, acc) =
        if index >= String.size text then Int.toString acc
        else
          loop ( index + 1
               , (acc * 31 + Char.ord (String.sub (text, index)))
                 mod 1000003
               )
    in
      loop (0, 7)
    end

  fun reportFile path =
    case readFile path of
      SOME contents =>
        if contents <> "" then TextIO.output (TextIO.stdErr, contents) else ()
    | NONE => ()

  fun compileCached (input, output, flags) =
    if pathExists output then true
    else
      let
        val unique =
          String.map
            (fn character => if Char.isAlphaNum character then character
                             else #"_")
            (Real.toString (Time.toReal (Time.now ())))
        val temporary = output ^ ".tmp-" ^ unique
        val log = output ^ ".log"
        val command =
          "clang " ^ flags ^ " -c " ^ shellQuote input ^ " -o " ^
          shellQuote temporary ^ " > " ^ shellQuote log ^ " 2>&1"
        val succeeded = OS.Process.isSuccess (OS.Process.system command)
        val moved =
          if succeeded then
            ((OS.FileSys.rename {old = temporary, new = output}; true)
             handle _ => pathExists output)
          else false
        val _ =
          if moved then ()
          else
            ( OS.FileSys.remove temporary handle _ => ()
            ; reportFile log
            )
        val _ = OS.FileSys.remove log handle _ => ()
      in
        moved
      end

  type nativeLinking =
    { objects : string list
    , fallback : string list
    , flags : string list
    }

  fun buildError (code, message) =
    ( TextIO.output
        (TextIO.stdErr, "yack: [" ^ code ^ "] " ^ message ^ "\n")
    ; NONE)

  fun findNative natives (package, library) =
    List.find
      (fn (spec : DriverTypes.nativeLibrary) =>
        #package spec = package andalso #name spec = library)
      natives

  fun nativePackageKey (dependencyAliases, package) =
    if List.exists (fn alias => alias = package) dependencyAliases then
      package
    else ""

  fun absoluteFrom (root, path) =
    if OS.Path.isAbsolute path then path
    else OS.Path.concat (root, path)

  fun isHeader name =
    String.isSuffix ".h" name orelse String.isSuffix ".hpp" name orelse
    String.isSuffix ".hh" name

  fun headerPaths dir =
    let
      fun walk (seen, dir) =
        if List.exists (fn visited => visited = dir) seen then []
        else
          (case OS.FileSys.openDir dir of
             stream =>
               let
                 val seen = dir :: seen
                 fun entries acc =
                   case OS.FileSys.readDir stream of
                     NONE => (OS.FileSys.closeDir stream; List.rev acc)
                   | SOME name =>
                       let
                         val path = OS.Path.concat (dir, name)
                         val nested =
                           if OS.FileSys.isDir path handle _ => false then
                             walk (seen, path)
                           else []
                       in
                         entries
                           (if isHeader name then path :: nested @ acc
                            else nested @ acc)
                       end
               in
                 entries []
               end)
        handle _ => []
    in
      walk ([], dir)
    end

  fun sortStrings items =
    let
      fun insert (item, []) = [item]
        | insert (item, head :: rest) =
            if item < head then item :: head :: rest
            else head :: insert (item, rest)
    in
      List.foldl insert [] items
    end

  fun headerStamps dirs =
    List.map
      (fn path => path ^ "=" ^ fileStamp path)
      (sortStrings (List.concat (List.map headerPaths dirs)))

  fun pkgConfigQuery (packageName, log) =
    let
      val command =
        "pkg-config --cflags --libs " ^ shellQuote packageName ^
        " > " ^ shellQuote log ^ " 2>&1"
      val succeeded = OS.Process.isSuccess (OS.Process.system command)
      val output =
        case readFile log of SOME text => text | NONE => ""
      val _ = OS.FileSys.remove log handle _ => ()
      val words = List.map shellWord (String.tokens Char.isSpace output)
    in
      (succeeded, words, String.concatWith " " (String.tokens Char.isSpace output))
    end

  fun pkgConfigResolver logPath =
    let
      val memo = ref ([] : (string * (bool * string list * string)) list)
      fun get name =
        case List.find (fn (cached, _) => cached = name) (!memo) of
          SOME (_, result) => result
        | NONE =>
            let val result = pkgConfigQuery (name, logPath) in
              memo := (name, result) :: !memo;
              result
            end
    in
      get
    end

  fun isLinkWord word =
    String.isPrefix "-l" word orelse String.isPrefix "-L" word orelse
    String.isPrefix "-Wl," word

  fun resolveNatives (natives, nativeDeps, sanitize, pkgConfigLog,
                      dependencyAliases, entryPackage) =
    let
      val query = pkgConfigResolver pkgConfigLog
      val cacheRootPath = cacheRoot ()
      val cacheReady =
        case cacheRootPath of
          NONE => false
        | SOME root => mkdirAll root
      val sanitizeWords =
        List.map shellWord (String.tokens Char.isSpace sanitize)
      val noNative = {objects = [], fallback = [], flags = [] : string list}
      fun addLinking (left, right) =
        { objects = #objects left @ #objects right
        , fallback = #fallback left @ #fallback right
        , flags = #flags left @ #flags right
        }

      fun configWords (package, spec) =
        case #pkgConfig spec of
          NONE => SOME ([], [])
        | SOME name =>
            let
              val (ok, words, detail) = query name
            in
              if ok then
                SOME
                  ( List.filter (fn word => not (isLinkWord word)) words
                  , List.filter isLinkWord words )
              else
                buildError
                  ( "E3053"
                  , "pkg-config package `" ^ name ^
                    "` (required by Yack package `" ^ package ^
                    "`) failed: " ^ detail )
            end

      fun linkingFor (package, spec, configCompile, configLink) =
        let
          val sources =
            List.map (fn p => absoluteFrom (#root spec, p)) (#sources spec)
          val includes =
            List.map (fn p => absoluteFrom (#root spec, p)) (#includeDirs spec)
          val compileFlags =
            sanitizeWords @
            ["-ffunction-sections", "-fdata-sections"] @
            List.map (fn dir => "-I " ^ shellQuote dir) includes @
            List.map shellWord (#cflags spec) @
            configCompile
          val flagsText = String.concatWith " " compileFlags ^ " "

          val key =
            hashText
              (String.concatWith "|"
                 ([ "yack-" ^ BuildInfo.commit
                  , package ^ "/" ^ #name spec
                  , String.concatWith "," sources
                  , String.concatWith "," includes
                  , String.concatWith "," (List.map fileStamp sources)
                  , String.concatWith "," (headerStamps includes)
                  ] @ compileFlags))
          fun compileOne source =
            let
              val base = OS.Path.file source
              val stem =
                if String.isSuffix ".c" base then
                  String.substring (base, 0, String.size base - 2)
                else base
              val root =
                case cacheRootPath of SOME value => value | NONE => ""
              val object =
                OS.Path.concat
                  (root, #name spec ^ "-" ^ stem ^ "-" ^ key ^ ".o")
            in
              if compileCached (source, object, flagsText) then
                SOME (shellQuote object)
              else NONE
            end
          val direct = compileFlags @ List.map shellQuote sources
          val built =
            if null sources then SOME ([], [])
            else if cacheReady then
              let
                val results = List.map compileOne sources
                val allBuilt =
                  List.all
                    (fn result =>
                      case result of SOME _ => true | NONE => false)
                    results
              in
                if allBuilt then
                  SOME (List.mapPartial (fn result => result) results, [])
                else SOME ([], direct)
              end
            else SOME ([], direct)
        in
          case built of
            NONE => NONE
          | SOME (objects, fallback) =>
              SOME
                { objects = objects
                , fallback = fallback
                , flags =
                    List.map (fn lib => shellWord ("-l" ^ lib)) (#libs spec) @
                    List.map shellWord (#ldflags spec) @
                    configLink
                }
        end

      fun resolveSpec (package, spec) =
        let
          val sources =
            List.map (fn p => absoluteFrom (#root spec, p)) (#sources spec)
          val includes =
            List.map (fn p => absoluteFrom (#root spec, p)) (#includeDirs spec)
        in
          case List.find (fn path => not (pathExists path)) sources of
            SOME path =>
              buildError
                ( "E3055"
                , "C source not found: " ^ path ^ " (package " ^ package ^ ")" )
          | NONE =>
              (case List.find
                       (fn path =>
                         not (OS.FileSys.isDir path handle _ => false))
                       includes of
                 SOME path =>
                   buildError
                     ( "E3055"
                     , "C include directory not found: " ^ path ^
                       " (package " ^ package ^ ")" )
               | NONE =>
                   (case configWords (package, spec) of
                      NONE => NONE
                    | SOME (configCompile, configLink) =>
                        linkingFor (package, spec, configCompile, configLink)))
        end

      fun resolveOne (package, library) =
        let
          val key = nativePackageKey (dependencyAliases, package)

          val label = if key = "" then entryPackage else package
        in
          case findNative natives (key, library) of

            NONE =>
              SOME {objects = [], fallback = [],
                    flags = [shellWord ("-l" ^ library)]}
          | SOME spec =>
              (case #error spec of
                 SOME (code, message) => buildError (code, message)
               | NONE => resolveSpec (label, spec))
        end

      fun loop [] acc = SOME (List.foldl addLinking noNative (List.rev acc))
        | loop (dependency :: rest) acc =
            (case resolveOne dependency of
               NONE => NONE
             | SOME linking => loop rest (linking :: acc))
    in
      loop nativeDeps []
    end

  fun compileProject (style : style) interactive dev mode reserve trim release file outputPath display =
    let
      val checkStart = Time.now ()
      val writtenLabel =
        case display of
          SOME name => "Wrote " ^ name ^ ".ll"
        | NONE => "Wrote LLVM IR"
      val compilingLabel =
        case display of
          SOME name => "Compiling " ^ name
        | NONE => "Compiling program"
      fun lower checked =
        let val lowerStart = Time.now () in
          case lowerChecked mode file checked of
            NONE => false
          | SOME program =>
              let
                val emitStart = Time.now ()
                val llvmPath = outputPath ^ ".ll"
                val (llvmText, nativeDeps) =
                  Llvm.generate (mode, reserve, program)
                val _ =
                  if interactive then
                    stepTimed
                      ( style, TextIO.stdErr, "Lowered to typed IR"
                      , formatDuration (elapsed lowerStart)
                      )
                  else ()
              in
                if not (writeText llvmPath llvmText) then
                  ( TextIO.output
                      ( TextIO.stdErr
                      , "yack: cannot write `" ^ llvmPath ^ "`\n"
                      )
                  ; false
                  )
                else
                  let
                    val logPath = outputPath ^ ".clang.log"
                    val pkgConfigLogPath = outputPath ^ ".pkgconfig.log"
                    val sanitize =
                      if Memory.poisonEnabled () then
                        "-fsanitize=address -g -fno-omit-frame-pointer "
                      else ""
                    val optimize =
                      if trim then
                        "-Os -ffunction-sections -fdata-sections " ^
                        "-Wl,--gc-sections "
                      else if release then
                        "-O3 "
                      else if dev then
                        "-O0 "
                      else
                        "-O2 "

                    val strip =
                      if trim andalso not (Memory.poisonEnabled ()) then
                        "-Wl,--strip-all "
                      else
                        ""

                    val resolved =
                      resolveNatives
                        (#natives checked, nativeDeps, sanitize,
                         pkgConfigLogPath, #dependencyAliases checked,
                         #entryPackage checked)
                    val command =
                      case resolved of
                        NONE => NONE
                      | SOME linking =>
                          let
                            val tailWords =
                              #objects linking @ #fallback linking @
                              #flags linking
                            val tail =
                              if null tailWords then ""
                              else " " ^ String.concatWith " " tailWords
                          in
                            SOME
                              ( "clang " ^ optimize ^ strip ^ sanitize ^
                                "-Wno-override-module -o " ^
                                shellQuote outputPath ^ " " ^
                                shellQuote llvmPath ^ tail ^ " > " ^
                                shellQuote logPath ^ " 2>&1"
                              )
                          end
                    val _ =
                      if interactive then
                        stepTimed
                          ( style, TextIO.stdErr, writtenLabel
                          , formatDuration (elapsed emitStart)
                          )
                      else ()
                  in
                    case command of
                      NONE => false
                    | SOME command =>
                        let

                          val _ =
                            if OS.Process.getEnv "YACK_PRINT_LINK" = SOME "1" then
                              TextIO.output
                                ( TextIO.stdErr
                                , "yack-link: " ^ command ^ "\n"
                                )
                            else ()
                          val succeeded =
                            runCaptured
                              ( style, TextIO.stdErr, interactive
                              , compilingLabel
                              , command, logPath
                              )
                        in
                          if succeeded andalso interactive then
                            (case fileSizeOpt outputPath of
                               SOME bytes =>
                                 binaryStep
                                   (style, TextIO.stdErr, outputPath, bytes)
                             | NONE => ())
                          else ();
                          succeeded
                        end
                  end
              end
        end
    in
      case loadWithMode mode file of
        NONE => false
      | SOME checked =>
          ( if interactive then
              stepTimed
                ( style, TextIO.stdErr, "Checked " ^ file
                , formatDuration (elapsed checkStart)
                )
            else ()
          ; lower checked
          )
    end

  fun build mode reserve trim release file outputPath =
    let
      val style = makeStyle (ColorAuto, Posix.FileSys.stderr)
      val interactive = progressEnabled Posix.FileSys.stderr
    in
      if compileProject style interactive false mode reserve trim release file outputPath
           (SOME outputPath) then
        0
      else 1
    end

  fun runFile mode reserve trim release file =
    let
      val style = makeStyle (ColorAuto, Posix.FileSys.stderr)
      val interactive = progressEnabled Posix.FileSys.stderr
      val outputPath = OS.FileSys.tmpName ()
      val llvmPath = outputPath ^ ".ll"
      val logPath = outputPath ^ ".clang.log"
      val pkgConfigLogPath = outputPath ^ ".pkgconfig.log"
      fun cleanup () =
        ( OS.FileSys.remove outputPath handle _ => ()
        ; OS.FileSys.remove llvmPath handle _ => ()
        ; OS.FileSys.remove logPath handle _ => ()
        ; OS.FileSys.remove pkgConfigLogPath handle _ => ()
        )
    in
      if not (compileProject style interactive true mode reserve trim release file outputPath NONE) then
        ( cleanup (); 1 )
      else
        let
          val _ =
            if interactive then
              runningStep (style, TextIO.stdErr, "Running " ^ file)
            else ()
          val code = runProgram outputPath
          val _ = cleanup ()
        in
          code
        end
    end
end
