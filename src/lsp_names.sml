structure LspNames =
struct
  open LspText

  type context =
    { qualifiers : (string * string) list

    , unqualified : (string * string) list

    , localTypes : string list
    }

  val empty : context = {qualifiers = [], unqualified = [], localTypes = []}

  fun isNameChar character =
    Char.isAlphaNum character orelse character = #"_" orelse
    character = #"."

  fun takeWord text =
    let
      val size = String.size text
      fun loop index =
        if index < size then
          let val character = String.sub (text, index) in
            if Char.isAlphaNum character orelse character = #"_" orelse
               character = #"/" orelse character = #"-"
            then loop (index + 1) else index
          end
        else size
    in
      String.substring (text, 0, loop 0)
    end

  fun importLines text =
    let
      val size = String.size text
      fun loop (start, acc) =
        if start >= size then List.rev acc
        else
          let
            fun newline index =
              if index >= size then size
              else if String.sub (text, index) = #"\n" then index
              else newline (index + 1)
            val stop = newline start
            val line = String.substring (text, start, stop - start)
          in
            loop (stop + 1, (start, line) :: acc)
          end
    in
      loop (0, [])
    end

  fun trimSubstring (text, start, stop) =
    let
      fun left index =
        if index < stop andalso Char.isSpace (String.sub (text, index))
        then left (index + 1) else index
      fun right index =
        if index >= start andalso Char.isSpace (String.sub (text, index))
        then right (index - 1) else index
      val start = left start
      val stop = right (stop - 1) + 1
    in
      if stop <= start then "" else String.substring (text, start, stop - start)
    end

  fun importPathAndItems line =
    let
      val text = trim line
    in
      if not (String.isPrefix "import " text) then NONE
      else
        let
          val rest = trim (String.extract (text, 7, NONE))
          val size = String.size rest
          fun stopAt index =
            if index >= size then index
            else
              let val character = String.sub (rest, index) in
                if Char.isSpace character orelse character = #"{"
                then index else stopAt (index + 1)
              end
          val stop = stopAt 0
          val path = String.substring (rest, 0, stop)
          val path =
            if String.isSuffix "." path then
              String.substring (path, 0, String.size path - 1)
            else path
          fun find index character =
            if index >= size then NONE
            else if String.sub (rest, index) = character then SOME index
            else find (index + 1) character
        in
          if path = "" then NONE
          else
            case find 0 #"{" of
              NONE => NONE
            | SOME openIndex =>
                (case find (openIndex + 1) #"}" of
                   NONE => NONE
                 | SOME closeIndex =>
                     SOME (path, rest, openIndex + 1, closeIndex))
        end
    end

  fun aliasAfter text =
    let
      val rest = trim text
      val name =
        if String.isPrefix "as " rest then
          takeWord (trim (String.extract (rest, 3, NONE)))
        else ""
    in
      if name = "" then NONE else SOME name
    end

  fun internalKey path = String.map (fn #"/" => #"." | character => character) path

  fun lastSegment path =
    case List.rev (String.fields (fn character => character = #"/") path) of
      segment :: _ => segment
    | [] => path

  fun unqualifiedItems (path, rest, openIndex, closeIndex) =
    let
      val prefix = internalKey path
      val inner = String.substring (rest, openIndex, closeIndex - openIndex)
      fun itemOf item =
        let
          val words = String.tokens Char.isSpace (trim item)
          val words =
            case words of
              "type" :: rest => rest
              | _ => words
        in
          case words of
            original :: "as" :: alias :: _ =>
              SOME (alias, prefix ^ "." ^ original)
          | original :: _ => SOME (original, prefix ^ "." ^ original)
          | [] => NONE
        end
    in
      List.mapPartial itemOf
        (String.fields (fn character => character = #",") inner)
    end

  fun contextOfText text =
    let
      fun addLine (line, context) =
        let
          val trimmed = trim line
          val {qualifiers, unqualified, localTypes} = context
        in
          if not (String.isPrefix "import " trimmed) then context
          else
            case importPathAndItems trimmed of
              SOME (path, rest, openIndex, closeIndex) =>
                let
                  val alias =
                    aliasAfter
                      (String.extract (rest, closeIndex + 1, NONE))
                  val qualifier =
                    case alias of SOME name => name | NONE => lastSegment path
                  val qualifiers =
                    if qualifier = "_" then qualifiers
                    else (qualifier, internalKey path) :: qualifiers
                  val items =
                    if alias = SOME "_" then []
                    else unqualifiedItems (path, rest, openIndex, closeIndex)
                in
                  { qualifiers = qualifiers
                  , unqualified = items @ unqualified
                  , localTypes = localTypes
                  }
                end
            | NONE =>
                let
                  val rest = trim (String.extract (trimmed, 7, NONE))
                  val path = takeWord rest
                  val alias = aliasAfter (String.extract (rest, String.size path, NONE))
                  val qualifier =
                    case alias of SOME name => name | NONE => lastSegment path
                in
                  if path = "" orelse qualifier = "_" then context
                  else
                    { qualifiers = (qualifier, internalKey path) :: qualifiers
                    , unqualified = unqualified
                    , localTypes = localTypes
                    }
                end
        end
    in
      List.foldl addLine empty (String.fields (fn character => character = #"\n") text)
    end

  fun declaredTypeNames program =
    List.foldl
      (fn (declaration, names) =>
        case declaration of
          Ast.DType {name, ...} => name :: names
        | Ast.DAlias {name, ...} => name :: names
        | Ast.DDatatype {name, ...} => name :: names
        | _ => names)
      []
      program

  fun contextOf (program, text) =
    let val parsed = contextOfText text in
      { qualifiers = #qualifiers parsed
      , unqualified = #unqualified parsed
      , localTypes = declaredTypeNames program
      }
    end

  fun sourceName name =
    let
      fun lastAfter separators text =
        List.foldl
          (fn (separator, current) =>
            case List.rev (String.tokens (fn c => c = separator) current) of
              last :: _ => last
            | [] => current)
          text separators
    in
      lastAfter [#".", #"/"] name
    end

  fun modulePathOfBinding (binding : Resolve.binding) =
    let
      val parts = String.tokens (fn character => character = #".") (#name binding)
    in
      case parts of
        first :: _ =>
          if String.isPrefix "$" first then
            let
              val keyParts = List.take (parts, List.length parts - 1)
              val key = String.concatWith "." keyParts
              val key = String.extract (key, 1, NONE) handle _ => key
            in
              SOME (String.map (fn #"." => #"/" | character => character) key)
            end
          else NONE
      | [] => NONE
    end

  fun displayName (context : context, name : string) =
    if not (String.isPrefix "$" name) then name
    else
      let
        val member = sourceName name
        val parts = String.tokens (fn character => character = #".") name
        val moduleName =
          case parts of
            [] => ""
          | [_] => ""
          | _ => String.concatWith "."
                   (List.take (parts, List.length parts - 1))
        val moduleName =
          if String.isPrefix "$" moduleName then
            String.extract (moduleName, 1, NONE)
          else moduleName
      in

        if List.exists (fn candidate => candidate = member) (#localTypes context)
        then member
        else
          case List.find
                 (fn (_, internal) => internal = name orelse
                                      internal = moduleName ^ "." ^ member)
                 (#unqualified context) of
            SOME (bound, _) => bound
          | NONE =>
              (case List.find
                      (fn (_, key) => key = moduleName) (#qualifiers context) of
                 SOME (qualifier, _) => qualifier ^ "." ^ member
               | NONE => Diag.displayName name)
      end

  fun renderText (context, text) =
    let
      val size = String.size text
      fun isStart index =
        index = 0 orelse not (isNameChar (String.sub (text, index - 1)))
      fun keywordAt index =
        if not (isStart index) then NONE
        else if String.isPrefix "borrow " (String.extract (text, index, NONE))
        then SOME (7, "&")
        else if String.isPrefix "consume " (String.extract (text, index, NONE))
        then SOME (8, "!")
        else NONE
      fun nameEnd index =
        if index < size andalso isNameChar (String.sub (text, index))
        then nameEnd (index + 1) else index
      fun loop (index, start, acc) =
        if index >= size then
          String.concat (List.rev (String.substring (text, start, size - start) :: acc))
        else if String.sub (text, index) = #"$" andalso
                index + 1 < size andalso
                isNameChar (String.sub (text, index + 1)) then
          let val stop = nameEnd (index + 1) in
            loop (stop, stop,
                  displayName (context, String.substring (text, index, stop - index)) ::
                  String.substring (text, start, index - start) :: acc)
          end
        else
          case keywordAt index of
            SOME (width, replacement) =>
              loop (index + width, index + width,
                    replacement :: String.substring (text, start, index - start) :: acc)
          | NONE => loop (index + 1, start, acc)
    in
      loop (0, 0, [])
    end

  fun typeText context ty =
    renderText (context, typeTextPlain [] ty)
  and typeTextPlain visited ty =
    let
      fun fieldText (field, fieldTy) =
        field ^ " : " ^ typeTextPlain visited fieldTy
      fun recordText fields =
        "{ " ^ String.concatWith ", " (List.map fieldText fields) ^ " }"
    in
      case Types.prune ty of
        Types.TCon {name, fields, ...} =>
          if List.null fields then name
          else if List.exists (fn candidate => candidate = name) visited then name
          else
            name ^ " = " ^
            typeTextPlain (name :: visited) (Types.TRecord fields)
      | Types.TRecord fields => recordText fields
      | Types.TTuple values =>
          String.concatWith " * " (List.map (typeTextPlain visited) values)
      | Types.TConsume inner =>
          (case Types.prune inner of

             Types.TFun (params, result) =>
               "consume (" ^
               Types.functionShapeWith (typeTextPlain visited) (params, result) ^
               ")"
           | _ => "consume " ^ typeTextPlain visited inner)
      | Types.TAtMost inner =>
          (case Types.prune inner of

             Types.TFun (params, result) =>
               "@(" ^
               Types.functionShapeWith (typeTextPlain visited) (params, result) ^
               ")"
           | _ => "@(" ^ typeTextPlain visited inner ^ ")")
      | Types.TBorrow (inner, mutable, provenance) =>
          "borrow " ^ (if mutable then "mut " else "") ^
          typeTextPlain visited inner ^
          (case provenance of
             NONE => ""
           | SOME index => " from " ^ Int.toString index)
      | _ => Types.toString ty
    end

  fun selectiveAlias (text, name) =
    let
      fun inLine line =
        case importPathAndItems line of
          NONE => NONE
        | SOME (_, rest, openIndex, closeIndex) =>
            let
              val inner =
                String.substring (rest, openIndex, closeIndex - openIndex)
              fun aliasOf item =
                case String.tokens Char.isSpace (trim item) of
                  [original] => if original = name then SOME original else NONE
                | original :: "as" :: alias :: _ =>
                    if original = name then SOME alias else NONE
                | _ => NONE
            in
              case List.find Option.isSome
                     (List.map aliasOf
                        (String.fields (fn character => character = #",") inner)) of
                SOME (SOME alias) => SOME alias
              | _ => NONE
            end
    in
      case List.find Option.isSome
             (List.map inLine
                (String.fields (fn character => character = #"\n") text)) of
        SOME (SOME alias) => SOME alias
      | _ => NONE
    end
end
