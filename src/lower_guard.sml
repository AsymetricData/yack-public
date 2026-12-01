structure LowerGuard =
struct
  val exprType = LowerTrace.exprType
  val regionFreeType = LowerTrace.regionFreeType
  val typeNeedsDrop = LowerDrop.typeNeedsDrop

  fun isPlaceExpression expression =
    case expression of
      Ir.Var _ => true
    | Ir.Field _ => true
    | Ir.TupleIndex _ => true
    | Ir.Borrow _ => true
    | _ => false

  fun protectsContainer name =
    name = "array_push" orelse name = "array_push_unchecked" orelse
    name = "array_set" orelse name = "array_set_unchecked" orelse
    name = "array_put" orelse name = "array_put_arena" orelse
    name = "array_length" orelse
    name = "array_length_borrow" orelse
    name = "array_get" orelse name = "array_get_unchecked" orelse
    name = "array_get_borrow_view" orelse
    name = "array_get_copy_borrow" orelse
    name = "array_kernel_length" orelse
    name = "array_kernel_capacity" orelse
    name = "array_kernel_load" orelse
    name = "array_kernel_borrow" orelse
    name = "array_kernel_take" orelse
    name = "array_kernel_drop" orelse
    name = "array_kernel_write" orelse
    name = "array_kernel_reserve" orelse
    name = "array_kernel_shrink" orelse
    name = "array_kernel_set_length" orelse
    name = "map_set" orelse name = "map_remove" orelse
    name = "map_length" orelse name = "map_has" orelse
    name = "map_get" orelse
    name = "map_keys" orelse
    name = "map_keys_borrow"

  fun protectsBytes name =
    name = "bytes_to_string" orelse
    name = "bytes_to_string_range" orelse
    name = "bytes_header_end"

  fun protectContainer (cx : LowerCtx.t) (arguments, build) =
    case arguments of
      first :: rest =>
        if typeNeedsDrop (exprType first) andalso
           not (isPlaceExpression first)
        then
          let
            val tempCounter = #tempCounter cx
            val index = !tempCounter
            val _ = tempCounter := index + 1
            val name = "__yack_borrow_temp_" ^ Int.toString index
            val ty = exprType first
            val call = build (Ir.Var (name, ty, NONE) :: rest)
          in
            Ir.Let
              ( [(name, ty, first)]
              , call
              , [{name = name, ty = ty, skip = [], site = NONE}]
              )
          end
        else build arguments
    | [] => build arguments

  fun protectArguments (cx : LowerCtx.t) (arguments, build) =
    let
      val tempCounter = #tempCounter cx
      fun loop ([], done) = build (List.rev done)
        | loop (argument :: rest, done) =
            if typeNeedsDrop (exprType argument) andalso
               not (isPlaceExpression argument)
            then
              let
                val index = !tempCounter
                val _ = tempCounter := index + 1
                val name = "__yack_sys_temp_" ^ Int.toString index
                val ty = exprType argument
              in
                Ir.Let
                  ( [(name, ty, argument)]
                  , loop (rest, Ir.Var (name, ty, NONE) :: done)
                  , [{name = name, ty = ty, skip = [], site = NONE}]
                  )
              end
            else loop (rest, argument :: done)
    in
      loop (arguments, [])
    end

  fun copyIrType ty =
    case ty of
      Ir.Int _ => true
    | Ir.Float _ => true
    | Ir.Bool => true
    | Ir.Unit => true
    | Ir.TFun _ => true

    | Ir.TClosure _ => false
    | Ir.TBorrow (_, false) => true
    | Ir.TData (_, _, copy) => copy
    | Ir.TTuple values => List.all copyIrType values
    | Ir.TRecord (fields, _) =>
        List.all (fn (_, fieldTy) => copyIrType fieldTy) fields
    | _ => false

  fun safeStoreValue expression =
    let val ty = exprType expression in
      if regionFreeType ty then true
      else
        case ty of

          Ir.TBorrow _ => false
        | _ =>
            if not (copyIrType ty) then

              true
            else
              case expression of
                Ir.Ctor (_, _, argument, _, _) =>
                  (case argument of
                     NONE => true
                   | SOME value => safeStoreValue value)
              | Ir.Tuple (values, _) =>
                  List.all safeStoreValue values
              | Ir.Record (fields, _) =>
                  List.all
                    (fn (_, value) => safeStoreValue value)
                    fields
              | Ir.Copy (value, _) => safeStoreValue value
              | _ => false
    end

  fun validateUninitArray (cx : LowerCtx.t) (name, resultTy, span) =
    if name <> "array_make_uninit" then ()
    else
      case resultTy of
        Ir.TArray (Ir.Int _) => ()
      | Ir.TArray (Ir.Float _) => ()
      | Ir.TArray Ir.Bool => ()
      | Ir.TArray element =>
          LowerReport.report cx
            "E3040"
            "`array_make_uninit` requires a primitive element type"
            span
            ["element type: " ^ Ir.tyToString element]
            ["use `array_make (value, count)` for owned elements"]
      | _ => ()

  fun validateArrayStore (cx : LowerCtx.t) (name, arguments, span) =
    let
      val stackMode = #stackMode cx
      val stored =
        case LowerBuiltins.arrayStoreIndex name of
          SOME index =>
            (case List.drop (arguments, index) of
               value :: _ => SOME value
             | [] => NONE)
        | NONE => NONE
      fun reject message =
        LowerReport.report cx "E0702" message span
          [ "Copy values may alias; an array element must be owned by the container" ]
          [ "use an Affine datatype for owned array elements"
          , "or store a Copy primitive/record without heap allocation"
          ]
    in
      case stored of
        NONE => ()
      | SOME value =>
          (case exprType value of
             Ir.TData (_, _, true) =>
               if stackMode then
                 (if safeStoreValue value then ()
                  else reject
                    ("stack mode cannot prove that the value stored by `" ^
                     name ^ "` outlives the container"))
               else reject
                 "cannot store a Copy datatype in an array: the container owns heap storage"
           | _ =>
               if not stackMode then ()
               else if safeStoreValue value then ()
               else reject
                 ("stack mode cannot prove that the value stored by `" ^
                  name ^ "` outlives the container"))
    end

  fun validateMapStore (cx : LowerCtx.t) (name, arguments, span) =
    let
      val stackMode = #stackMode cx
      val stored =
        case (name, arguments) of
          ("map_set", [_, _, value]) => SOME value
        | _ => NONE
      fun reject message =
        LowerReport.report cx "E0702" message span
          [ "a map value must live at least as long as the map" ]
          [ "store a freshly constructed value, a scalar, or a root-allocated value"
          , "bind the value in an outer scope if it is older than the map"
          ]
    in
      case stored of
        NONE => ()
      | SOME value =>
          if stackMode andalso not (safeStoreValue value) then
            reject
              ("stack mode cannot prove that the value stored by `" ^
               name ^ "` outlives the map")
          else ()
    end

  fun rank Ir.NativeStack = 0
    | rank Ir.Current = 1
    | rank Ir.Destination = 2
    | rank Ir.Root = 3
  fun worst (a, b) =
    case (a, b) of
      (NONE, _) => b
    | (_, NONE) => a
    | (SOME x, SOME y) => SOME (if rank x <= rank y then x else y)
  fun nthOption (values, index) =
    SOME (List.nth (values, index)) handle _ => NONE
  fun lookup (environment, name) =
    case List.find (fn (candidate, _) => candidate = name) environment of
      SOME (_, site) => SOME site
    | NONE => SOME Ir.Destination
  fun siteOf (environment, expression) =
    case expression of
      Ir.Var (name, ty, _) =>
        if LowerEscape.hasPointers ty then lookup (environment, name)
        else NONE
    | Ir.Ctor (_, _, argument, _, siteRef) =>
        worst (SOME (Ir.baseSite (!siteRef)),
               case argument of
                 SOME value => siteOf (environment, value)
               | NONE => NONE)
    | Ir.Bin (operator, _, _, _, siteRef) =>
        if operator = "^" then SOME (Ir.baseSite (!siteRef)) else NONE
    | Ir.StringBuiltin (name, _, _, siteRef) =>
        if LowerBuiltins.stringProduces name
        then SOME (Ir.baseSite (!siteRef)) else NONE
    | Ir.BytesBuiltin (name, _, _, siteRef) =>
        if LowerBuiltins.bytesProducesString name
        then SOME (Ir.baseSite (!siteRef)) else NONE
    | Ir.Call (_, _, resultTy, escapes) =>
        if LowerEscape.hasPointers resultTy then
          SOME (if !escapes then Ir.Destination else Ir.Current)
        else NONE
    | Ir.Apply (_, _, resultTy) =>
        if LowerEscape.hasPointers resultTy then SOME Ir.Destination
        else NONE
    | Ir.If (_, thenBranch, elseBranch, ty) =>
        if LowerEscape.hasPointers ty then
          worst (siteOf (environment, thenBranch),
                 siteOf (environment, elseBranch))
        else NONE
    | Ir.Let (bindings, body, _) =>
        let
          fun extend ((name, ty, value), environment) =
            case siteOf (environment, value) of
              SOME site =>
                if LowerEscape.hasPointers ty then
                  (name, site) :: environment
                else environment
            | NONE => environment
          val extended = List.foldl extend environment bindings
        in
          siteOf (extended, body)
        end
    | Ir.Match (scrutinee, branches, ty) =>
        if not (LowerEscape.hasPointers ty) then NONE
        else
          let
            val scrutineeSite = siteOf (environment, scrutinee)
            fun extend (pattern, environment) =
              let
                fun add (name, environment) =
                  (name, case scrutineeSite of
                           SOME site => site
                         | NONE => Ir.Destination) :: environment
              in
                List.foldl add environment
                  (LowerEscape.irPatternNames pattern)
              end
            fun branchSite (pattern, _, body, _) =
              siteOf (extend (pattern, environment), body)
          in
            List.foldl
              (fn (branch, site) => worst (site, branchSite branch))
              NONE branches
          end
    | Ir.Tuple (values, ty) =>
        if LowerEscape.hasPointers ty then
          List.foldl
            (fn (value, site) =>
               worst (site, siteOf (environment, value)))
            NONE values
        else NONE
    | Ir.Record (fields, ty) =>
        if LowerEscape.hasPointers ty then
          List.foldl
            (fn ((_, value), site) =>
               worst (site, siteOf (environment, value)))
            NONE fields
        else NONE
    | Ir.Field (base, _, ty) =>
        if LowerEscape.hasPointers ty then siteOf (environment, base)
        else NONE
    | Ir.TupleIndex (base, _, ty) =>
        if LowerEscape.hasPointers ty then siteOf (environment, base)
        else NONE
    | Ir.RawField _ => NONE
    | Ir.Borrow (_, value, _) => siteOf (environment, value)
    | Ir.Copy (value, _) => siteOf (environment, value)
    | Ir.Closure _ => NONE
    | Ir.ClosureRef _ => NONE
    | _ => NONE

  fun verifyRegions (cx : LowerCtx.t) =
    let
      val report = LowerReport.report cx
    in
        if #mode cx <> Memory.Stack then ()
        else
          let
            val zeroSpan = { start = Pos.start, stop = Pos.start }
            fun verifyFunction ({ name, params, result, body, ... } : Ir.funDef) =
              let
                val parameterEnvironment =
                  List.map (fn (parameter, _) => (parameter, Ir.Destination))
                    params
                val reported = ref false
                fun failed (code, message, hint) =
                  if !reported then ()
                  else
                    ( reported := true
                    ; report code message zeroSpan
                        ["a value built in the current activation region can be freed before this use"]
                        [hint]
                    )
                fun describe expression =
                  case expression of
                    Ir.Var (variable, _, _) => "variable `" ^ variable ^ "`"
                  | Ir.Ctor (_, constructor, _, _, _) =>
                      "constructor `" ^ constructor ^ "`"
                  | Ir.Call (callee, _, _, _) => "call to `" ^ callee ^ "`"
                  | Ir.StringBuiltin (builtin, _, _, _) => "`" ^ builtin ^ "`"
                  | Ir.BytesBuiltin (builtin, _, _, _) => "`" ^ builtin ^ "`"
                  | Ir.Bin ("^", _, _, _, _) => "concatenation"
                  | Ir.Record _ => "record"
                  | Ir.Tuple _ => "tuple"
                  | Ir.Let _ => "let"
                  | Ir.Match _ => "match"
                  | _ => "expression"
                fun requireOut (environment, expression, hint) =
                  case siteOf (environment, expression) of
                    SOME Ir.Current =>
                      failed ("E0701",
                        "in `" ^ name ^ "`, a " ^ describe expression ^
                        " built in the activation region may escape",
                        hint)
                  | SOME Ir.NativeStack =>
                      failed ("E0704",
                        "in `" ^ name ^ "`, a " ^ describe expression ^
                        " allocated on the native stack may escape",
                        "construct the value in the destination region")
                  | _ => ()
                fun walk environment expression =
                  case expression of
                    Ir.Call (callee, arguments, _, escapes) =>
                      let
                        fun checkArguments (index, remaining) =
                          case remaining of
                            [] => ()
                          | argument :: rest =>
                              ( if !escapes andalso
                                   LowerEscape.calleeKeeps (callee, index)
                                then
                                  requireOut (environment, argument,
                                    "mark the call escaping, or build the argument in the destination region")
                                else ()
                              ; checkArguments (index + 1, rest)
                              )
                      in
                        ( checkArguments (0, arguments)
                        ; List.app (walk environment) arguments
                        )
                      end
                  | Ir.Apply (callee, arguments, _) =>
                      let
                        fun checkArguments (functionIndex, remaining) =
                          case remaining of
                            [] => ()
                          | argument :: rest =>
                              ( if LowerEscape.applyKeeps (name, callee, functionIndex)
                                then
                                  requireOut (environment, argument,
                                    "mark the call escaping, or build the argument in the destination region")
                                else ()
                              ; checkArguments (functionIndex + 1, rest)
                              )
                      in
                        ( walk environment callee
                        ; checkArguments (0, arguments)
                        )
                      end
                  | Ir.ArrayBuiltin (builtin, arguments, _, _) =>
                      ( if LowerBuiltins.arrayEscapesStoredValue builtin then
                          case LowerBuiltins.arrayStoreIndex builtin of
                            SOME index =>
                              (case nthOption (arguments, index) of
                                 SOME argument =>
                                   requireOut (environment, argument,
                                     "root the value before storing it in a container")
                               | NONE => ())
                          | NONE => ()
                        else ()
                      ; List.app (walk environment) arguments
                      )
                  | Ir.MapBuiltin ("map_set", arguments, _, _) =>
                      ( List.app
                          (fn (argument, _) =>
                             requireOut (environment, argument,
                               "root the key and value before storing them in a map"))
                          arguments
                      ; List.app (fn (argument, _) => walk environment argument)
                          arguments
                      )
                  | Ir.Let (bindings, body, _) =>
                      let
                        fun extend ((name, ty, value), environment) =
                          ( walk environment value
                          ; case siteOf (environment, value) of
                              SOME site =>
                                if LowerEscape.hasPointers ty then
                                  (name, site) :: environment
                                else environment
                            | NONE => environment
                          )
                        val extended = List.foldl extend environment bindings
                      in
                        walk extended body
                      end
                  | Ir.Match (scrutinee, branches, _) =>
                      ( walk environment scrutinee
                      ; List.app
                          (fn (pattern, guard, branchBody, _) =>
                             ( case guard of
                                 NONE => ()
                               | SOME condition => walk environment condition
                             ; let
                                 fun add (name, environment) =
                                   (name, Ir.Destination) :: environment
                                 val extended =
                                   List.foldl add environment
                                     (LowerEscape.irPatternNames pattern)
                               in
                                 walk extended branchBody
                               end
                             ))
                          branches
                      )
                  | Ir.If (condition, thenBranch, elseBranch, _) =>
                      ( walk environment condition
                      ; walk environment thenBranch
                      ; walk environment elseBranch
                      )
                  | Ir.Tuple (values, _) => List.app (walk environment) values
                  | Ir.Record (fields, _) =>
                      List.app (fn (_, value) => walk environment value) fields
                  | Ir.Field (base, _, _) => walk environment base
                  | Ir.TupleIndex (base, _, _) => walk environment base
                  | Ir.RawField (base, _, _) => walk environment base
                  | Ir.Ctor (_, _, argument, _, _) =>
                      (case argument of
                         SOME value => walk environment value
                       | NONE => ())
                  | Ir.Bin (_, left, right, _, _) =>
                      ( walk environment left ; walk environment right )
                  | Ir.Neg (value, _) => walk environment value
                  | Ir.PrintString (value, _) => walk environment value
                  | Ir.StringBuiltin (_, arguments, _, _) =>
                      List.app (fn (value, _) => walk environment value) arguments
                  | Ir.BytesBuiltin (_, arguments, _, _) =>
                      List.app (fn (value, _) => walk environment value) arguments
                  | Ir.SysBuiltin (_, arguments, _) =>
                      List.app (walk environment) arguments
                  | Ir.MapBuiltin (_, arguments, _, _) =>
                      List.app (fn (value, _) => walk environment value) arguments
                  | Ir.Copy (value, _) => walk environment value
                  | Ir.Borrow (_, value, _) => walk environment value
                  | _ => ()
              in
                if LowerEscape.hasPointers result then
                  requireOut (parameterEnvironment, body,
                    "build the returned value in the destination region, or mark the call escaping")
                else ();
                walk parameterEnvironment body
              end
          in
            List.app verifyFunction (!(#emitted cx))
          end
    end
end
