structure LowerPattern =
struct
  fun make (cx : LowerCtx.t) =
    let
      val reportOnce = LowerReport.reportOnce cx
      val lookupDataDefinition = LowerLookup.lookupDataDefinition cx
      val literalFits = LowerTypes.literalFits
      val bindingTypeAt = #bindingTypeAt (LowerTypes.make cx)

      fun peelIrBorrow ty =
        case ty of
          Ir.TBorrow (inner, _) => (inner, true)
        | _ => (ty, false)

      fun borrowifyIrType ty =
        case ty of
          Ir.TBorrow _ => ty
        | Ir.TTuple types =>
            Ir.TTuple (List.map borrowifyIrType types)
        | Ir.TRecord (fields, _) =>
            let
              val viewFields =
                List.map (fn (name, fieldTy) =>
                  (name, borrowifyIrType fieldTy)) fields
            in

              Ir.TRecord (viewFields, Ir.structuralDiscipline viewFields)
            end
        | Ir.TString => Ir.TString
        | Ir.TData _ => Ir.TBorrow (ty, false)
        | Ir.TArray _ => Ir.TBorrow (ty, false)
        | Ir.TMap _ => Ir.TBorrow (ty, false)
        | _ => ty

      fun viewBinders (pattern, expected, borrowed) =
        let
          val (inner, here) = peelIrBorrow expected
          val borrowed = borrowed orelse here
          fun nth (types, i) = List.nth (types, i) handle Subscript => Ir.Unit
        in
          case pattern of
            Ast.PVar (_, span) => if borrowed then [span] else []
          | Ast.PTuple (patterns, _) =>
              let
                val types = case inner of Ir.TTuple types => types | _ => []
              in
                List.concat
                  (List.tabulate (List.length patterns, fn i =>
                     viewBinders (List.nth (patterns, i), nth (types, i), borrowed)))
              end
          | Ast.PRecord (fields, _) =>
              let
                val types = case inner of Ir.TRecord (types, _) => types | _ => []
                fun fieldTy name =
                  case List.find (fn (candidate, _) => candidate = name) types of
                    SOME (_, ty) => ty
                  | NONE => Ir.Unit
              in
                List.concat
                  (List.map (fn (name, sub) =>
                     viewBinders (sub, fieldTy name, borrowed)) fields)
              end
          | Ast.PConstructor (name, SOME sub, _) =>
              let
                val argumentTy =
                  case inner of
                    Ir.TData (specialised, _, _) =>
                      (case lookupDataDefinition specialised of
                         SOME definition =>
                           (case List.find (fn (constructor, _) => constructor = name)
                                   (#constructors definition) of
                              SOME (_, SOME ty) => ty
                            | _ => Ir.Unit)
                       | NONE => Ir.Unit)
                  | _ => Ir.Unit
              in
                viewBinders (sub, argumentTy, borrowed)
              end
          | Ast.PString (_, SOME sub, _) =>
              viewBinders (sub, Ir.TString, borrowed)
          | Ast.PBytes (_, SOME sub, _) =>
              viewBinders (sub, Ir.TArray (Ir.Int 8), borrowed)
          | _ => []
        end

      fun rejectWildcardDrop (span, ty) =
        if null (Ir.linearPaths (LowerDrop.isLinearData cx) (ty, [])) then ()
        else LowerDrop.rejectLinearDrop cx ("_", span, ty, [])

      fun lowerPattern substitution drops expected pattern =
        case pattern of
          Ast.PWildcard span =>
            ( if drops then rejectWildcardDrop (span, expected) else ()
            ; Ir.PWildcard )
        | Ast.PVar (name, span) =>
            Ir.PVar (name, bindingTypeAt substitution span)
        | Ast.PInt (value, span) =>
            let val pattern =
                    (case expected of
                       Ir.Int width =>
                         if literalFits width value then
                           Ir.PInt (value, expected)
                         else
                           ( reportOnce
                               ("int-pattern:" ^ Pos.toString (#start span))
                               "E2002"
                               ("integer pattern " ^ Int64.toString value ^
                                " does not fit in " ^ Int.toString width ^
                                " bits")
                               span [] [];
                             Ir.PInt (Int64.fromInt 0, expected) )
                     | _ => Ir.PInt (value, expected))
            in pattern
            end
        | Ast.PBool (value, _) => Ir.PBool value
        | Ast.PString (literal, rest, _) =>
            Ir.PString
              ( literal
              , Option.map
                  (fn subpattern =>
                    lowerPattern substitution drops Ir.TString subpattern)
                  rest
              , expected
              )
        | Ast.PBytes (bytes, rest, _) =>
            Ir.PBytes
              ( bytes
              , Option.map
                  (fn subpattern =>
                    lowerPattern substitution drops
                      (Ir.TArray (Ir.Int 8)) subpattern)
                  rest
              , expected
              )
        | Ast.PTuple (patterns, _) =>
            let
              val (innerExpected, borrowed) = peelIrBorrow expected
            in
              case innerExpected of
                Ir.TTuple types =>
                  let
                    val types =
                      if borrowed then List.map borrowifyIrType types
                      else types
                  in
                    if List.length patterns = List.length types then
                      Ir.PTuple
                        (ListPair.map
                           (fn (pattern, ty) =>
                             lowerPattern substitution drops ty pattern)
                           (patterns, types), innerExpected)
                    else Ir.PWildcard
                  end
              | _ => Ir.PWildcard
            end
        | Ast.PRecord (patterns, _) =>
            let
              val (innerExpected, borrowed) = peelIrBorrow expected
            in
              case innerExpected of
                Ir.TRecord (fields, _) =>
                  let
                    val fields =
                      if borrowed then
                        List.map
                          (fn (name, ty) =>
                             (name, borrowifyIrType ty))
                          fields
                      else fields
                  in
                    Ir.PRecord
                      (List.map
                         (fn (name, ty) =>
                           ( name
                           , case List.find
                                   (fn (candidate, _) => candidate = name)
                                   patterns of
                               SOME (_, pattern) =>
                                 lowerPattern substitution drops ty pattern
                             | NONE => Ir.PWildcard
                           ))
                         fields,
                       innerExpected)
                  end
              | _ => Ir.PWildcard
            end
        | Ast.PConstructor (name, argument, _) =>
            let
              val (innerExpected, borrowed) = peelIrBorrow expected
            in
              case innerExpected of
                Ir.TData (specialised, _, _) =>
                  (case lookupDataDefinition specialised of
                     SOME definition =>
                       (case List.find
                               (fn (constructor, _) => constructor = name)
                               (#constructors definition) of
                          SOME (_, argumentType) =>
                            let
                              val argumentType =
                                case argumentType of
                                  SOME ty =>
                                    SOME
                                      (if borrowed then borrowifyIrType ty
                                       else ty)
                                | NONE => NONE
                            in
                              Ir.PCtor
                                ( specialised
                                , name
                                , Option.map
                                    (lowerPattern substitution drops
                                       (case argumentType of
                                          SOME ty => ty
                                        | NONE => Ir.Unit))
                                    argument
                                , innerExpected
                                )
                            end
                        | NONE =>
                            ( reportOnce
                                ("pattern-constructor:" ^ name)
                                "E0607"
                                ("IR: unknown constructor `" ^ name ^ "`")
                                (Ast.patternSpan pattern)
                                []
                                [];
                              Ir.PWildcard ))
                   | NONE => Ir.PWildcard)
              | _ => Ir.PWildcard
            end
        | Ast.POr _ => raise Fail "internal: POr after desugar"
    in
      { viewBinders = viewBinders, lowerPattern = lowerPattern }
    end
end
