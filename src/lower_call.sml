structure LowerCall =
struct

  fun make (cx : LowerCtx.t)
        {typeAt, lowerType, copyIfNeeded, argumentIsConsumed, ctorSite,
         lowerSprintf} =
    let
      val arenaDepth = #arenaDepth cx

      fun report code message span notes hints =
        LowerReport.report cx code message span notes hints

      fun reportOnce key code message span notes hints =
        LowerReport.reportOnce cx key code message span notes hints

      fun traced kind span expression = LowerTrace.traced cx kind span expression

      fun isPlaceExpression expression = LowerGuard.isPlaceExpression expression

      fun protectsContainer name = LowerGuard.protectsContainer name

      fun protectsBytes name = LowerGuard.protectsBytes name

      fun protectContainer (arguments, build) = LowerGuard.protectContainer cx (arguments, build)

      fun protectArguments (arguments, build) = LowerGuard.protectArguments cx (arguments, build)

      fun validateUninitArray (name, resultTy, span) = LowerGuard.validateUninitArray cx (name, resultTy, span)

      fun validateArrayStore (name, arguments, span) = LowerGuard.validateArrayStore cx (name, arguments, span)

      fun validateMapStore (name, arguments, span) = LowerGuard.validateMapStore cx (name, arguments, span)

      fun lookupFunction name = LowerLookup.lookupFunction cx name

      fun lookupDeclaration name = LowerLookup.lookupDeclaration cx name

      fun lookupConstructor name = LowerLookup.lookupConstructor cx name

      fun lookupCall span = LowerLookup.lookupCall cx span

      fun lookupApplication span = LowerLookup.lookupApplication cx span

      fun instantiate substitution ty = LowerSpec.instantiate cx substitution ty

      fun deriveCallSubstitution callerSubstitution sigInfo callInfo =
        LowerSpec.deriveCallSubstitution cx callerSubstitution sigInfo callInfo

      val isArrayBuiltin = LowerBuiltins.isArrayBuiltin

      val isMapBuiltin = LowerBuiltins.isMapBuiltin

      val isStringBuiltin = LowerBuiltins.isStringBuiltin

      val isBytesBuiltin = LowerBuiltins.isBytesBuiltin

      val isSysBuiltin = LowerBuiltins.isSysBuiltin

      fun completeSubstitution sigInfo substitution =
        LowerSpec.completeSubstitution cx sigInfo substitution

      fun specializationNameWithValues name sigInfo substitution values =
        LowerSpec.specializationNameWithValues cx name sigInfo substitution values

      fun schedule (name, substitution, values) = LowerSpec.schedule cx (name, substitution, values)

      fun lookupFunEnv name = LowerLookup.lookupFunEnv cx name

      fun lowerExpr substitution expression = LowerCtx.lowerExpr cx substitution expression

      fun toDestination (destination, expression) =
        case (destination, expression) of
          (Ir.TClosure _, Ir.Closure (name, _)) =>
            Ir.Closure (name, destination)
        | (Ir.TClosure _, Ir.ClosureRef (name, _)) =>
            Ir.ClosureRef (name, destination)
        | _ => expression

      fun convertArguments (destinations, arguments) =
        case (destinations, arguments) of
          (destination :: rest, argument :: remaining) =>
            toDestination (destination, argument) ::
            convertArguments (rest, remaining)
        | _ => arguments

      fun paramsOf ty =
        case ty of
          Ir.TFun (params, _) => params
        | Ir.TClosure (_, params, _) => params
        | _ => []

      fun callDestinations (span, substitution, sigInfo) =
        List.map
          (fn paramTy =>
            case lowerType span (instantiate substitution paramTy) of
              SOME lowered => lowered
            | NONE => Ir.Unit)
          (#params sigInfo)

      fun lowerArrayBuiltin (substitution, name, arguments, loweredArguments, resultType, span, valueSubstitution) =
                ( validateArrayStore (name, loweredArguments, span)
                ; validateUninitArray (name, resultType, span)
                ; if name = "array_get_borrow" then
                    (case loweredArguments of
                       first :: _ =>
                         if not (isPlaceExpression first) then
                           report
                             "E0500"
                             "cannot borrow an array element from a temporary array"
                             span
                             ["the temporary array would be freed while the borrow is still alive"]
                             ["bind the array to a `val` first, then borrow one of its elements"]
                         else ()
                     | [] => ())
                  else ()
                ; let
                    val build =
                      if not (protectsContainer name) then
                        fn args =>
                          Ir.ArrayBuiltin (name, args, resultType,
                                           ref (Ir.Base Ir.Current))
                      else fn args =>
                        protectContainer
                          (args, fn protected =>
                            Ir.ArrayBuiltin (name, protected, resultType,
                                             ref (Ir.Base Ir.Current)))
                    val expression = build loweredArguments
                  in
                    if name = "array_new" orelse
                       name = "array_make" orelse
                       name = "array_make_uninit" orelse
                       name = "array_kernel_new"
                    then traced name span expression
                    else if name = "array_get" orelse
                            name = "array_get_unchecked" orelse
                            name = "array_kernel_load"
                    then copyIfNeeded resultType expression
                    else expression
                  end
                )

      fun lowerMapBuiltin (substitution, name, arguments, loweredArguments, resultType, span, valueSubstitution) =
                let
                  val _ = validateMapStore (name, loweredArguments, span)
                  val _ =
                    if name = "map_get_borrow" then
                      (case loweredArguments of
                         first :: _ =>
                           if not (isPlaceExpression first) then
                             report
                               "E0500"
                               "cannot borrow a map value from a temporary map"
                               span
                               ["the temporary map would be freed while the borrow is still alive"]
                               ["bind the map to a `val` first, then borrow one of its values"]
                           else ()
                       | [] => ())
                    else ()

                  val consumesKey =
                    name = "map_has" orelse name = "map_has_borrow" orelse
                    name = "map_get" orelse name = "map_get_copy_borrow" orelse
                    name = "map_get_borrow" orelse
                    name = "map_get_borrow_view" orelse name = "map_remove"
                  fun isPlaceExpression argument =
                    case argument of
                      Ast.EVar _ => true
                    | Ast.EField (_, base, _) => isPlaceExpression base
                    | Ast.ETupleIndex (_, base, _) => isPlaceExpression base
                    | _ => false
                  fun mark (index, remaining) =
                    case remaining of
                      [] => []
                    | argument :: rest =>
                        ( consumesKey andalso index = 1 andalso
                          not (isPlaceExpression argument)
                        ) :: mark (index + 1, rest)
                  val consumed = mark (0, arguments)
                in
                  let
                    val expression =
                      if not (protectsContainer name) then
                        Ir.MapBuiltin
                          (name, ListPair.zip (loweredArguments, consumed),
                           resultType, ref (Ir.Base Ir.Current))
                      else
                        protectContainer
                          ( loweredArguments
                          , fn protected =>
                              Ir.MapBuiltin
                                ( name
                                , ListPair.zip (protected, consumed)
                                , resultType
                                , ref (Ir.Base Ir.Current)
                                )
                          )
                  in
                    if name = "map_new" orelse name = "map_keys" orelse
                       name = "map_keys_borrow" orelse
                       name = "map_set" orelse name = "map_remove"
                    then traced ("map " ^ name) span expression
                    else if name = "map_get" then
                      copyIfNeeded resultType expression
                    else expression
                  end
                end

      fun lowerSysBuiltin (substitution, name, arguments, loweredArguments, resultType, span, valueSubstitution) =
                let
                  val _ =
                    if name = "sys.scratch_enter_all" then
                      arenaDepth := !arenaDepth + 1
                    else if name = "sys.scratch_leave" then
                      arenaDepth := Int.max (0, !arenaDepth - 1)
                    else ()
                  val _ =

                    if #stackMode cx andalso String.isPrefix "sys.chan_" name then
                      reportOnce
                        ("channel-stack:" ^ Pos.toString (#start span))
                        "E0527"
                        "channels need --memory=heap"
                        span
                        [ "the queue and its messages outlive the current thread's regions" ]
                        [ "build with `--memory=heap` to use yack/channel" ]
                    else ()
                in
                  Ir.SysBuiltin (name, loweredArguments, resultType)
                end

      fun lowerBytesBuiltin (substitution, name, arguments, loweredArguments, resultType, span, valueSubstitution) =
                let

                  val consumed =
                    case List.map (argumentIsConsumed substitution) arguments of
                      _ :: rest => if protectsBytes name then false :: rest
                                   else argumentIsConsumed substitution (hd arguments) :: rest
                    | [] => []
                  val expression =
                    if protectsBytes name then
                      protectContainer
                        ( loweredArguments
                        , fn protected =>
                            Ir.BytesBuiltin
                              ( name
                              , ListPair.zip (protected, consumed)
                              , resultType
                              , ref (Ir.Base Ir.Current)
                              )
                        )
                    else
                      Ir.BytesBuiltin
                        ( name
                        , ListPair.zip (loweredArguments, consumed)
                        , resultType
                        , ref (Ir.Base Ir.Current)
                        )
                in
                  traced ("bytes " ^ name) span expression
                end

      fun lowerClone (loweredArguments, resultType, span) =
                let
                  val _ =

                    case Ir.cloneOffender (LowerDrop.isLinearData cx) resultType of
                      NONE => ()
                    | SOME (offender, problem) =>
                        reportOnce
                          ("clone:" ^ Pos.toString (#start span))
                          "E3057"
                          ("`clone` cannot copy a value of type `" ^
                           Ir.tyToString offender ^ "`")
                          span
                          []
                          [Ir.cloneHint problem]
                in
                  case loweredArguments of
                    [operand] => Ir.Copy (operand, resultType)
                  | _ => Ir.UnitLit
                end

      fun lowerStringBuiltin (substitution, name, arguments, loweredArguments, resultType, span, valueSubstitution) =
                let
                  val expression =
                    Ir.StringBuiltin
                      ( name
                      , ListPair.zip
                          ( loweredArguments
                          , List.map (argumentIsConsumed substitution) arguments
                          )
                      , resultType
                      , ref (Ir.Base Ir.Current)
                      )
                in
                  traced ("string " ^ name) span expression
                end

      fun lowerExternView (substitution, name, arguments, loweredArguments, resultType, span, valueSubstitution) =
                let
                  val viewType = typeAt substitution span
                in
                  case viewType of
                    Ir.TBorrow (Ir.TRecord (_, Ir.DExtern _), _) =>
                      Ir.SysBuiltin ("extern_view", loweredArguments, viewType)
                  | _ =>
                      ( reportOnce
                          "extern-view-type"
                          "E3047"
                          "extern_view needs an extern record as its result"
                          span
                          [ "result type: " ^ Ir.tyToString viewType ]
                          [ "write `val view : borrow raw_stat = extern_view (buffer)`" ]
                      ; Ir.UnitLit )
                end

      fun lowerExternViewPtr (substitution, name, arguments, loweredArguments, resultType, span, valueSubstitution) =
                let
                  val viewType = typeAt substitution span
                in
                  case viewType of
                    Ir.TBorrow (Ir.TRecord (_, Ir.DExtern _), _) =>
                      Ir.SysBuiltin ("extern_view_ptr", loweredArguments, viewType)
                  | _ =>
                      ( reportOnce
                          "extern-view-ptr-type"
                          "E3047"
                          "extern_view_ptr needs an extern record as its result"
                          span
                          [ "result type: " ^ Ir.tyToString viewType ]
                          [ "write `val view : borrow addrinfo = extern_view_ptr (address, 48)`" ]
                      ; Ir.UnitLit )
                end

      fun lowerUserCall (substitution, name, arguments, loweredArguments, resultType, span, valueSubstitution) =
                     (case lookupCall span of
                        NONE =>
                          ( reportOnce
                              ("call:" ^ Pos.toString (#start span))
                              "E0604"
                              ("IR: no call information for `" ^ name ^ "`")
                              span
                              ["function values and local functions are not lowered yet"]
                              [];
                            Ir.UnitLit )
                      | SOME callInfo =>
                          (case lookupFunction (#name callInfo) of
                             NONE =>
                               ( reportOnce
                                   ("call-target:" ^ #name callInfo)
                                   "E0604"
                                   ("IR: unknown call target `" ^ #name callInfo ^ "`")
                                   span
                                   []
                                   [];
                                 Ir.UnitLit )
                           | SOME (_, sigInfo) =>
                               let
                                 val concreteSubstitution =
                                   deriveCallSubstitution
                                     substitution sigInfo callInfo
                                 val target =
                                   specializationNameWithValues
                                     (#name callInfo) sigInfo
                                     concreteSubstitution valueSubstitution
                                 val _ =

                                   if #stackMode cx andalso
                                      String.isPrefix
                                        "yack__yack_thread_spawn" target
                                   then
                                     case loweredArguments of
                                       body :: _ =>
                                         (case body of
                                            Ir.Closure _ => ()
                                          | Ir.ClosureRef _ => ()
                                          | _ =>
                                              reportOnce
                                                ("thread-spawn-capture:" ^
                                                 Pos.toString (#start span))
                                                "E0525"
                                                ("a capturing closure cannot be sent to a thread in stack mode")
                                                span
                                                [ "its captures live in this thread's regions, which the new thread does not own and the parent may release" ]
                                                [ "build with `--memory=heap` to send a capturing closure"
                                                , "or send a function without captures"
                                                ])
                                     | [] => ()
                                   else ()
                                 val _ =

                                   if #stackMode cx andalso
                                      String.isPrefix
                                        "yack__yack_thread_spawn" target andalso
                                      (case #params callInfo of
                                         param :: _ =>
                                           let
                                             fun nonUnitResult ty =
                                               case Types.prune ty of
                                                 Types.TConsume inner =>
                                                   nonUnitResult inner
                                               | Types.TFun (_, result) =>
                                                   (case Types.prune result of
                                                      Types.TUnit => false
                                                    | _ => true)
                                               | _ => false
                                           in
                                             nonUnitResult param
                                           end
                                       | [] => false)
                                   then
                                     reportOnce
                                       ("thread-spawn-result:" ^
                                        Pos.toString (#start span))
                                       "E0526"
                                       "a thread result needs --memory=heap"
                                       span
                                       [ "the result's cells and strings would live in the child's regions" ]
                                       [ "build with --memory=heap to return a value from a thread"
                                       , "or return unit from the thread body"
                                       ]
                                   else ()
                                 val _ =
                                   schedule
                                     (#name callInfo, concreteSubstitution,
                                      valueSubstitution)
                               in
                                 if completeSubstitution sigInfo concreteSubstitution then
                                   let

                                     val expectedResult =
                                       case lowerType span
                                              (instantiate concreteSubstitution
                                                 (#result sigInfo)) of
                                         SOME lowered => lowered
                                       | NONE => Ir.Unit
                                     val _ =

                                       if Ir.sameShape (resultType,
                                                        expectedResult) then ()
                                       else
                                         reportOnce
                                           ("call-result:" ^
                                            Pos.toString (#start span))
                                           "E0602"
                                           ("IR: `" ^ #name callInfo ^
                                            "` returns " ^
                                            Ir.tyToString resultType ^
                                            " but specialization `" ^ target ^
                                            "` returns " ^
                                            Ir.tyToString expectedResult)
                                           span
                                           [ "the checker and the lowering disagree on the call instantiation" ]
                                           [ "this is a compiler bug; report the file and the command" ]
                                   in
                                     Ir.Call
                                       ( target
                                       , convertArguments
                                           (callDestinations
                                              (span, concreteSubstitution,
                                               sigInfo),
                                            loweredArguments)
                                       , resultType
                                       , ref false
                                       )
                                   end
                                 else
                                   ( reportOnce
                                       ("generic-call:" ^ #name callInfo)
                                       "E0601"
                                       ("IR: cannot monomorphise `" ^ #name callInfo ^ "`")
                                       span
                                       ["the call has unresolved type variables: " ^
                                        String.concatWith ", "
                                          (List.map
                                             (fn (id, ty) =>
                                               Int.toString id ^ "=" ^
                                               Types.toString ty)
                                             concreteSubstitution)]
                                       [];
                                     Ir.Call
                                       (target, loweredArguments, resultType,
                                        ref false) )
                               end))

      fun lowerConstructorOrCall (substitution, name, arguments, loweredArguments, resultType, span, valueSubstitution) =
                (case lookupConstructor name of
                   SOME (_, _, _) =>
                     (case resultType of
                        Ir.TData (specialised, _, _) =>
                          traced ("constructor " ^ name) span
                            (Ir.Ctor
                               ( specialised
                               , name
                               , case loweredArguments of
                                   [argument] => SOME argument
                                 | _ => NONE
                               , resultType
                               , ctorSite resultType
                               )
                            )
                      | _ => Ir.UnitLit)
                 | NONE =>
                     lowerUserCall (substitution, name, arguments, loweredArguments, resultType, span, valueSubstitution)
                )

      fun lowerCall substitution (name, arguments, span) =
            let
              val resultType = typeAt substitution span
              val loweredArguments =
                List.map (lowerExpr substitution) arguments
              fun functionTarget value =
                case value of
                  Ir.ClosureRef (target, _) => SOME target
                | Ir.Closure (target, _) => SOME target
                | _ => NONE
              fun valueBindings index values =
                case values of
                  [] => []
                | value :: rest =>
                    (case functionTarget value of
                       SOME target =>
                         (index, target) :: valueBindings (index + 1) rest
                     | NONE => valueBindings (index + 1) rest)
              val valueSubstitution = valueBindings 0 loweredArguments
              val application = lookupApplication span
            in
              case lookupFunEnv name of
                SOME target =>
                  Ir.Call (target, loweredArguments, resultType, ref false)
              | NONE =>
              case application of
               SOME functionType =>
                 let
                   val loweredFunctionType =
                     case lowerType span
                            (instantiate substitution functionType) of
                       SOME lowered => lowered
                     | NONE => Ir.Unit
                 in
                   Ir.Apply
                     ( Ir.Var (name, loweredFunctionType, NONE)
                     , convertArguments
                         (paramsOf loweredFunctionType, loweredArguments)
                     , resultType
                     )
                 end
             | NONE =>
            let
              val printable =
                name = "print_int" orelse
                name = "print_int64" orelse
                name = "print_float" orelse
                name = "print_bool"
              val numericConversion =
                name = "int64_to_int" orelse name = "int_to_int64" orelse
                name = "int64_to_int_wrapping" orelse
                name = "int64_wrapping_add" orelse
                name = "int64_wrapping_sub" orelse
                name = "int64_wrapping_mul"
              val tokenBuiltin =
                name = "os.exit" orelse
                name = "new_token" orelse
                name = "consume_token" orelse
                name = "new_resource" orelse
                name = "drop_resource"
            in
              if name = "print_string" then
                let
                  val consume =
                    case arguments of
                      [argument] => argumentIsConsumed substitution argument
                    | _ => false
                  val argument =
                    case loweredArguments of
                      [value] => value
                    | _ => Ir.UnitLit
                in
                  Ir.PrintString (argument, consume)
                end
              else if name = "sprintf" then
                traced "sprintf" span
                  (lowerSprintf (span, arguments, loweredArguments))
              else if name = "clone" andalso
                      (case lookupDeclaration name of
                         NONE => true
                       | SOME _ => false) then
                lowerClone (loweredArguments, resultType, span)
              else if isArrayBuiltin name then
                lowerArrayBuiltin (substitution, name, arguments, loweredArguments, resultType, span, valueSubstitution)
              else if isMapBuiltin name then
                lowerMapBuiltin (substitution, name, arguments, loweredArguments, resultType, span, valueSubstitution)
              else if isSysBuiltin name then
                lowerSysBuiltin (substitution, name, arguments, loweredArguments, resultType, span, valueSubstitution)
              else if isBytesBuiltin name then
                lowerBytesBuiltin (substitution, name, arguments, loweredArguments, resultType, span, valueSubstitution)
              else if isStringBuiltin name then
                lowerStringBuiltin (substitution, name, arguments, loweredArguments, resultType, span, valueSubstitution)
              else if name = "extern_view" then
                lowerExternView (substitution, name, arguments, loweredArguments, resultType, span, valueSubstitution)
              else if name = "extern_view_ptr" then
                lowerExternViewPtr (substitution, name, arguments, loweredArguments, resultType, span, valueSubstitution)
              else if name = "c_ptr.of_int" orelse
                      name = "c_ptr.is_null" then
                Ir.SysBuiltin
                  (name, loweredArguments, typeAt substitution span)
              else if printable orelse numericConversion orelse tokenBuiltin then
                Ir.Call (name, loweredArguments, resultType, ref false)
              else
                lowerConstructorOrCall (substitution, name, arguments, loweredArguments, resultType, span, valueSubstitution)
            end
            end

    in
      {lowerCall = lowerCall}
    end
end
