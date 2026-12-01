structure LowerField =
struct

  fun make (cx : LowerCtx.t) {typeAt} =
    let
      val typeLowering = LowerTypes.make cx

      val findFieldIndex = #findFieldIndex typeLowering

      fun reportOnce key code message span notes hints =
        LowerReport.reportOnce cx key code message span notes hints

      fun lookupDataDefinition name = LowerLookup.lookupDataDefinition cx name

      fun lowerExpr substitution expression = LowerCtx.lowerExpr cx substitution expression

      fun lowerRecordField (substitution, field, base, span, resultType, fields) =
                  (case findFieldIndex field fields of
                     SOME index =>
                       Ir.Field
                         (lowerExpr substitution base, index, resultType)
                   | NONE =>
                       ( reportOnce
                           ("field:" ^ field)
                           "E0609"
                           ("IR: unknown record field `" ^ field ^ "`")
                           span
                           []
                           [];
                         Ir.UnitLit ))

      fun lowerExternField (substitution, field, base, span, resultType, offsets) =
                  (case List.find (fn (name, _) => name = field) offsets of
                     SOME (_, offset) =>
                       Ir.RawField
                         (lowerExpr substitution base, offset, resultType)
                   | NONE =>
                       ( reportOnce
                           ("extern-field:" ^ field)
                           "E0609"
                           ("IR: unknown extern record field `" ^ field ^ "`")
                           span
                           []
                           [];
                         Ir.UnitLit ))

      fun lowerBorrowedRecordField (substitution, field, base, span, resultType, fields) =
                  (case findFieldIndex field fields of
                     SOME index =>
                       Ir.Field
                         (lowerExpr substitution base, index, resultType)
                   | NONE =>
                       ( reportOnce
                           ("borrow-field:" ^ field)
                           "E0609"
                           ("IR: unknown record field `" ^ field ^ "`")
                           span
                           []
                           [];
                         Ir.UnitLit ))

      fun lowerDataField (substitution, field, base, span, resultType, baseType, dataName) =
                  (case lookupDataDefinition dataName of
                     NONE =>
                       ( reportOnce
                           ("data-field:" ^ dataName ^ "." ^ field)
                           "E0609"
                           ("IR: unknown datatype `" ^ dataName ^ "`")
                           span
                           []
                           [];
                         Ir.UnitLit )
                   | SOME definition =>
                       let
                         val payloadName = "__projected_payload"
                         fun branch (constructor, argument) =
                           case argument of
                             SOME (payloadTy as Ir.TRecord (fields, _)) =>
                               (case findFieldIndex field fields of
                                  NONE => NONE
                                | SOME index =>
                                    SOME
                                      ( Ir.PCtor
                                          ( dataName
                                          , constructor
                                          , SOME (Ir.PVar (payloadName, payloadTy))
                                          , baseType
                                          )
                                      , NONE
                                      , Ir.Field
                                          ( Ir.Var (payloadName, payloadTy, NONE)
                                          , index
                                          , resultType
                                          )
                                      , [ { name = payloadName
                                          , ty = payloadTy
                                          , skip = [[index]]
                                          , site = NONE
                                          }
                                        ]
                                      ))
                           | _ => NONE
                         val branches =
                           List.mapPartial branch (#constructors definition)
                       in
                         if List.length branches =
                            List.length (#constructors definition)
                         then
                           Ir.Match
                             ( lowerExpr substitution base
                             , branches
                             , resultType
                             )
                         else
                           ( reportOnce
                               ("data-field-constructor:" ^ dataName ^ "." ^ field)
                               "E0609"
                               ("IR: datatype `" ^ dataName ^
                                "` has no common field `" ^ field ^ "`")
                               span
                               []
                               [];
                             Ir.UnitLit )
                       end)

      fun lowerField substitution (field, base, span) =
        let
          val resultType = typeAt substitution span
          val baseType = typeAt substitution (Ast.exprSpan base)
        in
          case baseType of
            Ir.TRecord (fields, _) =>
              lowerRecordField (substitution, field, base, span, resultType, fields)
          | Ir.TBorrow (Ir.TRecord (fields, Ir.DExtern (offsets, _)), _) =>
              lowerExternField (substitution, field, base, span, resultType, offsets)
          | Ir.TBorrow (Ir.TRecord (fields, _), _) =>
              lowerBorrowedRecordField (substitution, field, base, span, resultType, fields)
          | Ir.TData (dataName, _, _) =>
              lowerDataField (substitution, field, base, span, resultType, baseType, dataName)
          | _ => Ir.UnitLit
        end
    in
      {lowerField = lowerField}
    end
end
