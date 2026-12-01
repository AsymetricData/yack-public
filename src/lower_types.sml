structure LowerTypes =
struct

fun literalFits width value =
  case width of
    8 =>
      value >= Int64.fromInt ~128 andalso value <= Int64.fromInt 127
  | 32 =>
      value >= Int64.fromInt ~2147483648 andalso
      value <= Int64.fromInt 2147483647
  | _ => true

fun literalText value =
  if value < Int64.fromInt 0 then "-" ^ Int64.toString (Int64.~ value)
  else Int64.toString value

fun sanitize text =
  String.implode
    (List.map
       (fn ch =>
         if Char.isAlphaNum ch orelse ch = #"_" then ch else #"_")
       (String.explode text))

fun mangleOperator name =
  let
    val inner =
      if String.size name >= 2 andalso String.isPrefix "(" name
         andalso String.isSuffix ")" name
      then String.substring (name, 1, String.size name - 2)
      else name
    fun word ch =
      case ch of
        #"!" => "bang" | #"$" => "dollar" | #"%" => "percent"
      | #"&" => "amp" | #"*" => "star" | #"+" => "plus"
      | #"-" => "minus" | #"/" => "slash" | #":" => "colon"
      | #"<" => "lt" | #"=" => "eq" | #">" => "gt"
      | #"?" => "question" | #"@" => "at" | #"^" => "caret"
      | #"|" => "pipe" | #"~" => "tilde"

      | _ => "u" ^ Int.toString (Char.ord ch)
  in
    "op_" ^ String.concatWith "_" (List.map word (String.explode inner))
  end

fun symbolName name =
  let
    fun lastOpen index =
      if index < 0 then NONE
      else if String.sub (name, index) = #"(" then SOME index
      else lastOpen (index - 1)
  in
    case lastOpen (String.size name - 1) of
      SOME index =>
        if String.isSuffix ")" name then
          let
            val prefix = String.substring (name, 0, index)
            val operator =
              String.substring (name, index, String.size name - index)
          in
            if prefix = "" then "yack" ^ mangleOperator operator
            else "yackop_" ^ sanitize prefix ^ mangleOperator operator
          end
        else "yack_" ^ sanitize name
    | NONE => "yack_" ^ sanitize name
  end

fun sortFields fields =
  let
    fun insert ((name, ty), []) = [(name, ty)]
      | insert ((name, ty), (other as (otherName, _)) :: rest) =
          if name <= otherName then (name, ty) :: other :: rest
          else other :: insert ((name, ty), rest)
  in
    List.foldl (fn (field, sorted) => insert (field, sorted)) [] fields
  end

fun typeSuffix ty =
  case Types.prune (Types.concretize ty) of
    Types.TInt width => "int" ^ Int.toString width
  | Types.TFloat width => "float" ^ Int.toString width
  | Types.TBool => "bool"
  | Types.TUnit => "unit"
  | Types.TTuple fields =>
      "tuple" ^ String.concatWith "_" (List.map typeSuffix fields)
  | Types.TRecord fields =>
      "record" ^
      String.concatWith "_"
        (List.map (fn (name, ty) => name ^ typeSuffix ty) (sortFields fields))
  | Types.TCon {name, fields, property} =>
      "record_" ^ sanitize name ^
      String.concatWith "_"
        (List.map (fn (field, ty) => field ^ typeSuffix ty)
           (sortFields fields))
  | Types.TData (Types.Data {name, ...}) =>
      "data_" ^ sanitize name
  | Types.TDataApp (Types.Data {name, ...}, arguments) =>
      "data_" ^ sanitize name ^
      String.concatWith "_" (List.map typeSuffix arguments)
  | Types.TBorrow (inner, mutable, _) =>
      "borrow" ^ (if mutable then "mut_" else "") ^ typeSuffix inner
  | Types.TToken => "token"
  | Types.TResource => "resource"
  | Types.TString => "string"
  | Types.TCPtr => "c_ptr"
  | Types.TExternPtr name => "extern_" ^ sanitize name
  | Types.TArray inner => "array" ^ typeSuffix inner
  | Types.TMap inner => "map" ^ typeSuffix inner

  | Types.TConsume inner => "once_" ^ typeSuffix inner
  | Types.TAtMost inner => "atmost_" ^ typeSuffix inner

  | Types.TNat value => "nat" ^ Int.toString value
  | Types.TNatVar (id, _) => "natvar" ^ Int.toString id
  | _ => "any"

  fun make (cx : LowerCtx.t) =
    let
      val report = LowerReport.report cx
      val reportOnce = LowerReport.reportOnce cx
      val lookupDataInfo = LowerLookup.lookupDataInfo cx
      val dataDefinitions = #dataDefinitions cx
      val dataSeen = #dataSeen cx
      val lookupExpressionType = LowerLookup.lookupExpressionType cx
      val lookupBindingType = LowerLookup.lookupBindingType cx
      val lookupExternRecord = LowerLookup.lookupExternRecord cx
      val earlyDrops = #earlyDrops cx
      val earlyDropTable = SpanTable.make earlyDrops
      val builtinSpan = { start = Pos.start, stop = Pos.start }

      fun instantiate substitution ty =
        Types.concretize (Types.instantiateWith substitution ty)

fun findFieldIndex name fields =
  let
    fun loop (index, []) = NONE
      | loop (index, (candidate, _) :: rest) =
          if candidate = name then SOME index
          else loop (index + 1, rest)
  in
    loop (0, fields)
  end

      fun discipline Types.Copy = Ir.DCopy
        | discipline Types.Affine = Ir.DAffine
        | discipline Types.Linear = Ir.DLinear

      and anonymousDiscipline lowered =
        Ir.structuralDiscipline
          (List.map (fn (name, SOME value) => (name, value)
                      | (name, NONE) => (name, Ir.Unit)) lowered)

      val datatypeInfos = #datatypes cx
      fun parameterIds info =
        List.map
          (fn ty =>
            case Types.prune ty of
              Types.TVar (id, _) => id
            | Types.TEqVar (id, _) => id
            | Types.TNumVar (id, _) => id
            | Types.TNatVar (id, _) => id
            | _ => ~1)
          (#paramTypes info)
      val realFlags : (string * bool array) list ref =
        ref
          (List.map
             (fn info =>
               (#name info,
                Array.array (List.length (#paramTypes info), false)))
             datatypeInfos)
      fun flagsOf name =
        Option.map #2
          (List.find (fn (candidate, _) => candidate = name) (!realFlags))
      fun markOccurrence (flags, ids, ty) =
        let
          fun mark id =
            ListPair.app
              (fn (index, parameter) =>
                if parameter = id then Array.update (flags, index, true)
                else ())
              (List.tabulate (Array.length flags, fn index => index), ids)
          fun walk ty =
            case Types.prune ty of
              Types.TVar (id, _) => mark id
            | Types.TEqVar (id, _) => mark id
            | Types.TNumVar (id, _) => mark id
            | Types.TNatVar (id, _) => mark id
            | Types.TTuple types => List.app walk types
            | Types.TRecord fields => List.app (walk o #2) fields
            | Types.TCon {fields, ...} => List.app (walk o #2) fields
            | Types.TArray inner => walk inner
            | Types.TMap inner => walk inner
            | Types.TBorrow (inner, _, _) => walk inner
            | Types.TConsume inner => walk inner
            | Types.TAtMost inner => walk inner
            | Types.TFun (parameters, result) =>
                ( List.app walk parameters
                ; walk result )

            | Types.TDataApp (Types.Data {name, ...}, arguments) =>
                (case flagsOf name of
                   SOME targetFlags =>
                     if List.length arguments = Array.length targetFlags then
                       ListPair.app
                         (fn (argument, real) =>
                           if real then walk argument else ())
                         (arguments,
                          List.tabulate (Array.length targetFlags,
                            fn index => Array.sub (targetFlags, index)))
                     else List.app walk arguments
                 | NONE => List.app walk arguments)
            | _ => ()
        in
          walk ty
        end
      val _ =
        let
          fun pass () =
            let
              val changed = ref false
              val _ =
                List.app
                  (fn info =>
                    let
                      val flags =
                        case flagsOf (#name info) of
                          SOME flags => flags
                        | NONE => Array.array (0, false)
                      val ids = parameterIds info
                      val previous =
                        List.tabulate (Array.length flags,
                          fn index => Array.sub (flags, index))
                      val _ =
                        List.app
                          (fn (_, SOME ty) => markOccurrence (flags, ids, ty)
                            | (_, NONE) => ())
                          (#constructors info)
                      val current =
                        List.tabulate (Array.length flags,
                          fn index => Array.sub (flags, index))
                    in
                      if previous <> current then changed := true else ()
                    end)
                  datatypeInfos
            in
              if !changed then pass () else ()
            end
        in
          pass ()
        end
      fun realArguments name arguments =
        case flagsOf name of
          NONE => arguments
          | SOME flags =>
              if List.length arguments <> Array.length flags then arguments
              else
                List.map
                  (fn index => List.nth (arguments, index))
                  (List.filter
                     (fn index => Array.sub (flags, index))
                     (List.tabulate (List.length arguments, fn index => index)))

      fun erasePhantom ty =
        case Types.prune ty of
          Types.TTuple types => Types.TTuple (List.map erasePhantom types)
        | Types.TRecord fields =>
            Types.TRecord
              (List.map (fn (name, field) => (name, erasePhantom field))
                 fields)
        | Types.TCon {name, property, fields} =>
            Types.TCon
              { name = name
              , property = property
              , fields =
                  List.map (fn (field, fieldTy) =>
                    (field, erasePhantom fieldTy)) fields
              }
        | Types.TData data => Types.TData data
        | Types.TDataApp (data as Types.Data {name, ...}, arguments) =>
            Types.TDataApp
              (data, List.map erasePhantom (realArguments name arguments))
        | Types.TArray inner => Types.TArray (erasePhantom inner)
        | Types.TMap inner => Types.TMap (erasePhantom inner)
        | Types.TBorrow (inner, mutable, provenance) =>
            Types.TBorrow (erasePhantom inner, mutable, provenance)
        | Types.TConsume inner => Types.TConsume (erasePhantom inner)
        | Types.TAtMost inner => Types.TAtMost (erasePhantom inner)
        | Types.TFun (parameters, result) =>
            Types.TFun (List.map erasePhantom parameters, erasePhantom result)
        | other => other

      fun lowerType span ty =
  case Types.prune (Types.concretize ty) of
    Types.TInt width => SOME (Ir.Int width)
  | Types.TFloat width => SOME (Ir.Float width)
  | Types.TBool => SOME Ir.Bool
  | Types.TUnit => SOME Ir.Unit
  | Types.TTuple types =>
      let
        val lowered = List.map (lowerType span) types
      in
        if List.all (fn SOME _ => true | NONE => false) lowered then
          SOME (Ir.TTuple (List.map (fn SOME value => value | NONE => Ir.Unit) lowered))
        else NONE
      end
  | Types.TRecord fields =>
      let
        val sorted = sortFields fields
        val lowered =
          List.map (fn (name, ty) => (name, lowerType span ty)) sorted
      in
        if List.all (fn (_, SOME _) => true | (_, NONE) => false) lowered then
          SOME
            (Ir.TRecord
               (List.map
                  (fn (name, SOME value) => (name, value)
                    | (name, NONE) => (name, Ir.Unit))
                  lowered,
                anonymousDiscipline lowered))
        else NONE
      end
  | Types.TCon {name, fields, property, ...} =>
      let
        val sorted =
          case lookupExternRecord name of
            SOME _ => fields
          | NONE => sortFields fields
        val lowered =
          List.map (fn (field, ty) => (field, lowerType span ty)) sorted
      in
        if List.all (fn (_, SOME _) => true | (_, NONE) => false) lowered then
          let
            val loweredFields =
              List.map
                (fn (field, SOME value) => (field, value)
                  | (field, NONE) => (field, Ir.Unit))
                lowered
            val discipline =
              case lookupExternRecord name of
                SOME (size, offsets) => Ir.DExtern (offsets, size)
              | NONE => discipline property
          in
            SOME (Ir.TRecord (loweredFields, discipline))
          end
        else NONE
      end
  | Types.TData (Types.Data {name, property, ...}) =>
      let val specialised = ensureData (name, [])
          val copy = !property = Types.Copy
      in
        SOME (Ir.TData (specialised, [], copy))
      end
  | Types.TDataApp (data as Types.Data {name, property, ...}, arguments) =>
      let
        val copy = !property = Types.Copy
        val specialised = ensureData (name, arguments)

        val loweredArguments =
          List.map
            (fn argument =>
              case lowerType span argument of
                SOME lowered => lowered
              | NONE => Ir.Unit)
            (realArguments name arguments)
      in
        SOME (Ir.TData (specialised, loweredArguments, copy))
      end
  | Types.TBorrow (inner, mutable, _) =>
      (case lowerType span inner of
         SOME lowered => SOME (Ir.TBorrow (lowered, mutable))
       | NONE => NONE)
  | Types.TMap inner =>
      (case lowerType span inner of
         SOME lowered => SOME (Ir.TMap lowered)
       | NONE => NONE)
  | Types.TConsume inner =>

      (case Types.prune inner of
         Types.TFun (params, result) =>
           lowerFunType (fn (ps, res) => Ir.TClosure (Ir.Once, ps, res))
             (span, params, result)
       | _ => lowerType span inner)
  | Types.TAtMost inner =>
      (case Types.prune inner of
         Types.TFun (params, result) =>
           lowerFunType (fn (ps, res) => Ir.TClosure (Ir.AtMost, ps, res))
             (span, params, result)
       | _ => lowerType span inner)
  | Types.TFun (params, result) =>
      lowerFunType Ir.TFun (span, params, result)
  | Types.TToken => SOME Ir.TToken
  | Types.TResource => SOME Ir.TResource
  | Types.TString => SOME Ir.TString
  | Types.TNat _ =>
      ( reportOnce
          "type-nat"
          "E0600"
          "IR: a natural is a type argument, not a value type"
          span
          ["natural parameters are erased at lowering; a constructor cannot store one"]
          [];
        NONE )
  | Types.TNatVar _ =>
      ( reportOnce
          "type-nat-var"
          "E0600"
          "IR: a natural is a type argument, not a value type"
          span
          ["natural parameters are erased at lowering; a constructor cannot store one"]
          [];
        NONE )
  | Types.TCPtr => SOME Ir.TCPtr
  | Types.TExternPtr name => SOME (Ir.TExternPtr name)
  | Types.TArray inner =>
      (case lowerType span inner of
         SOME lowered => SOME (Ir.TArray lowered)
       | NONE => NONE)
  | other =>
      ( reportOnce
          ("type:" ^ Types.toString other)
          "E0600"
          ("IR: unsupported type `" ^ Types.toString other ^ "`")
          span
          ["the backend cannot represent this type yet"]
          [];
        NONE )

  and lowerFunType make (span, params, result) =
      let
        val loweredParams = List.map (lowerType span) params
        val loweredResult = lowerType span result
      in
        if List.all (fn SOME _ => true | NONE => false) loweredParams andalso
           (case loweredResult of SOME _ => true | NONE => false)
        then
          SOME
            (make
               ( List.map
                   (fn SOME value => value | NONE => Ir.Unit)
                   loweredParams
               , case loweredResult of
                   SOME value => value
                 | NONE => Ir.Unit
               ))
        else NONE
      end

and ensureData (sourceName, arguments) =
  let

    val allConcreteArguments = List.map Types.concretize arguments
    val concreteArguments = realArguments sourceName allConcreteArguments
    val suffix =
      if List.null concreteArguments then ""
      else "__" ^
           String.concatWith "_"
             (List.map (typeSuffix o erasePhantom) concreteArguments)
    val specialisedName =
      "yack_data_" ^ sanitize sourceName ^ suffix
  in
    if StringSet.insert (dataSeen, specialisedName) then
      (case lookupDataInfo sourceName of
         NONE =>
           ( report
               "E0605"
               ("IR: unknown datatype `" ^ sourceName ^ "`")
               builtinSpan
               []
               []
           ; specialisedName
           )
       | SOME datatypeInfo =>
           let
             fun lowerConstructor (constructor, argument) =
               ( constructor
               , case argument of
                   NONE => NONE
                 | SOME argumentTy =>
                     let
                       val concrete =
                         Types.instantiateParameters
                           (#paramTypes datatypeInfo)
                           allConcreteArguments
                           argumentTy
                     in
                       lowerType builtinSpan concrete
                     end
               )
             val constructors =
               List.map lowerConstructor (#constructors datatypeInfo)
             val parameters =
               List.map
                 (fn argument =>
                   case lowerType builtinSpan argument of
                     SOME lowered => lowered
                   | NONE => Ir.Unit)
                 concreteArguments
             val definition =
               { name = specialisedName
               , sourceName = sourceName
               , prelude = #prelude datatypeInfo
               , parameters = parameters
               , constructors = constructors
               , linear =
                   Types.joinProperties
                     (#effective datatypeInfo ::
                      List.map Types.propertyOf concreteArguments)
                   = Types.Linear
               }
           in
             InlineData.register definition;
             dataDefinitions := definition :: !dataDefinitions;
             specialisedName
           end)
    else specialisedName
  end

      fun typeAt substitution span =
  case lookupExpressionType span of
    SOME ty =>
      (case lowerType span (instantiate substitution ty) of
         SOME lowered => lowered
       | NONE => Ir.Unit)
  | NONE =>
      ( reportOnce
          ("missing-expr-type:" ^ Pos.toString (#start span))
          "E0603"
          "IR: missing expression type"
          span
          ["the type checker did not record this expression"]
          [];
        Ir.Unit )

      fun bindingTypeAt substitution span =
  case lookupBindingType span of
    SOME ty =>
      (case lowerType span (instantiate substitution ty) of
         SOME lowered => lowered
       | NONE => Ir.Unit)
  | NONE =>
      ( reportOnce
          ("missing-binding-type:" ^ Pos.toString (#start span))
          "E0603"
          "IR: missing binding type"
          span
          []
          [];
        Ir.Unit )

      fun earlyDropsAt substitution span =
  case SpanTable.lookup (earlyDropTable, span) of
    NONE => []
  | SOME drops =>
      List.mapPartial
        (fn {name, ty, skip, ...} =>
          case lowerType span (instantiate substitution ty) of
            SOME lowered => SOME {name = name, ty = lowered, skip = skip, site = SOME span}
          | NONE => NONE)
        drops

    in
      { typeSuffix = typeSuffix
      , lowerType = lowerType
      , typeAt = typeAt
      , bindingTypeAt = bindingTypeAt
      , earlyDropsAt = earlyDropsAt
      , sortFields = sortFields
      , findFieldIndex = findFieldIndex
      , sanitize = sanitize
      }
    end
end
