structure LlvmData =
struct
  open LlvmTypes

  fun findData (datatypes : Ir.dataDef list, name) =
    List.find (fn definition => #name definition = name) datatypes

  fun preludeOptionNames (datatypes : Ir.dataDef list) =
    let
      val names = StringSet.create 8
      fun add definition =
        if #prelude definition andalso #sourceName definition = "option"
           andalso
           (case #constructors definition of
              [("None", NONE), ("Some", SOME _)] => true
            | _ => false)
        then ignore (StringSet.insert (names, #name definition))
        else ()
      val _ = List.app add datatypes
    in
      names
    end

  fun constructorPayloadTypes (definition : Ir.dataDef) =
    List.mapPartial
      (fn (_, argument) => Option.map storageTy argument)
      (#constructors definition)

  fun dataStructTy (definition : Ir.dataDef) =
    "{ " ^
    String.concatWith ", "
      ("i32" :: "i1" :: constructorPayloadTypes definition) ^
    " }"

  fun layoutText (definition : Ir.dataDef) = dataStructTy definition

  fun unitInitializer (definition : Ir.dataDef, tag) =
    "{ i32 " ^ Int.toString tag ^ ", i1 true" ^
    String.concat
      (List.map (fn ty => ", " ^ ty ^ " zeroinitializer")
         (constructorPayloadTypes definition)) ^
    " }"

  fun constructorInfo (definition : Ir.dataDef) constructor =
    let
      fun loop (tag, payloadField, []) = NONE
        | loop (tag, payloadField, (name, argument) :: rest) =
            if name = constructor then
              SOME (tag, payloadField, argument)
            else
              loop
                ( tag + 1
                , case argument of SOME _ => payloadField + 1 | NONE => payloadField
                , rest
                )
    in
      loop (0, 2, #constructors definition)
    end
end
