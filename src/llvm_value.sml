structure LlvmValue =
struct
  open LlvmTypes
  structure B = LlvmBuild

  fun insertOperand (value : value) =
    if isUnit (#ty value) then ("i8", "0")
    else (llvmTy (#ty value), #text value)

  fun coerce (cx : LlvmCtx.t) (value : value, target : Ir.ty) =
    LlvmOp.coerce cx (value, target)

  fun borrowedAggregateTy ty =
    case ty of
      Ir.TBorrow (inner, _) =>
        (case inner of
           Ir.TRecord _ => SOME inner
         | Ir.TTuple _ => SOME inner
         | _ => NONE)
    | _ => NONE

  fun readAggregateField (cx : LlvmCtx.t, prefix : string,
                          value : value, index : int, fieldTy : Ir.ty) =
    case borrowedAggregateTy (#ty value) of
      SOME inner =>
        let
          val pointer =
            B.getelementptr (cx, prefix ^ ".p", llvmTy inner, #text value,
                             [("i32", "0"), ("i32", Int.toString index)])
        in
          B.load (cx, prefix, storageTy fieldTy, pointer)
        end
    | NONE =>
        B.extractvalue (cx, prefix, llvmTy (#ty value), #text value, index)

  fun derefBorrowedAggregate (cx : LlvmCtx.t) (value : value) =
    case borrowedAggregateTy (#ty value) of
      SOME inner =>
        { text = B.load (cx, "aggregate.load", llvmTy inner, #text value)
        , ty = inner, const = false }
    | NONE => value

  fun findData (cx : LlvmCtx.t) name = LlvmData.findData (#datatypes cx, name)

  fun dataStructTy (_ : LlvmCtx.t) definition =
    LlvmData.dataStructTy definition

  fun constructorInfo (_ : LlvmCtx.t) definition constructor =
    LlvmData.constructorInfo definition constructor

  fun lowerTuple (cx : LlvmCtx.t) (values : value list, ty : Ir.ty) =
    let
      val structTy = llvmTy ty
      fun insert (index, value, previous) =
        let
          val operand = coerce cx (value, elementType cx ty index)
          val (operandTy, operandText) = insertOperand operand
        in
          B.insertvalue (cx, "agg", structTy, previous, operandTy,
                         operandText, index)
        end
    in
      case values of
        [] => { text = "undef", ty = ty, const = false }
      | _ =>
          let
            fun loop (index, remaining, previous) =
              case remaining of
                [] => previous
              | value :: rest =>
                  loop (index + 1, rest, insert (index, value, previous))
          in
            { text = loop (0, values, "undef"), ty = ty, const = false }
          end
    end

  and elementType (_ : LlvmCtx.t) (ty : Ir.ty) index =
    let
      fun nthOr fallback values =
        List.nth (values, index) handle _ => fallback
    in
      case ty of
        Ir.TTuple types => nthOr Ir.Unit types
      | Ir.TRecord (fields, _) => #2 (nthOr ("?", Ir.Unit) fields)
      | _ => Ir.Unit
    end

  fun lowerRecord (cx : LlvmCtx.t) (fields : (string * value) list, ty : Ir.ty) =
    let
      val structTy = llvmTy ty
      fun insert (index, (_, value), previous) =
        let
          val operand = coerce cx (value, elementType cx ty index)
          val (operandTy, operandText) = insertOperand operand
        in
          B.insertvalue (cx, "agg", structTy, previous, operandTy,
                         operandText, index)
        end
      val values = List.map (fn (name, value) => (name, value)) fields
    in
      case values of
        [] => { text = "undef", ty = ty, const = false }
      | _ =>
          let
            fun loop (index, remaining, previous) =
              case remaining of
                [] => previous
              | pair :: rest =>
                  loop (index + 1, rest, insert (index, pair, previous))
          in
            { text = loop (0, values, "undef"), ty = ty, const = false }
          end
    end

  fun inlinePayloadTypes (cx : LlvmCtx.t) dataName =
    case findData cx dataName of
      SOME definition =>
        List.mapPartial (fn (_, argument) => argument)
          (#constructors definition)
    | NONE => []

  fun copyNeeded (cx : LlvmCtx.t) (ty : Ir.ty) =
    case ty of
      Ir.TString => true
    | Ir.TData _ => true
    | Ir.TTuple types => List.exists (copyNeeded cx) types
    | Ir.TRecord (fields, _) =>
        List.exists (fn (_, t) => copyNeeded cx t) fields
    | _ => false

  fun scalarTy (_ : LlvmCtx.t) (ty : Ir.ty) =
    case ty of
      Ir.Int _ => true
    | Ir.Bool => true
    | Ir.Float _ => true
    | Ir.Unit => true
    | _ => false

  fun cellPointer (cx : LlvmCtx.t) (dataName, value : value) =
    case #ty value of
      Ir.TBorrow _ => #text value
    | _ =>
        if InlineData.isInline dataName then
          let
            val slot = LlvmLocal.allocStack cx (#ty value)
            val _ = B.store (cx, llvmTy (#ty value), #text value, slot)
          in
            slot
          end
        else #text value

  fun readBorrowed (cx : LlvmCtx.t) (value : value, ty : Ir.ty) =
    case #ty value of
      Ir.TBorrow _ =>
        if #ty value = ty then

          value
        else
          (case ty of
             Ir.TString => value
           | Ir.TData _ => value
           | Ir.TTuple _ => derefBorrowedAggregate cx value
           | Ir.TRecord _ => derefBorrowedAggregate cx value
           | Ir.Unit => value
           | _ =>
               { text = B.load (cx, "copy.deref", storageTy ty, #text value)
               , ty = ty
               , const = false
               })
    | _ => value

  fun copyValue (cx : LlvmCtx.t) (value, ty : Ir.ty) =
    let val value = readBorrowed cx (value, ty) in
    case ty of
      Ir.TData (dataName, _, _) =>
        if InlineData.isInline dataName then
          let
            val source =
              case #ty value of
                Ir.TBorrow _ =>
                  B.load (cx, "copy.load", llvmTy ty, #text value)
              | _ => #text value
          in
            if not (List.exists (copyNeeded cx) (inlinePayloadTypes cx dataName))
            then { text = source, ty = ty, const = false }
            else
              let val reg =
                    B.call (cx, "copy", llvmTy ty, "yack_copy_" ^ dataName,
                            llvmTy ty ^ " " ^ source)
              in
                { text = reg, ty = ty, const = false }
              end
          end
        else
        let val reg =
              B.call (cx, "copy", "ptr", "yack_copy_" ^ dataName,
                      "ptr " ^ #text value)
        in
          { text = reg, ty = ty, const = false }
        end
    | Ir.TTuple types =>
        let
          fun extract (index, ty) =
            let val reg =
                  B.extractvalue (cx, "copyfield", llvmTy (#ty value),
                                  #text value, index)
            in
              copyValue cx ({ text = reg, ty = ty, const = false }, ty)
            end
          fun loop (index, remaining, acc) =
            case remaining of
              [] => List.rev acc
            | fieldTy :: rest =>
                loop (index + 1, rest, extract (index, fieldTy) :: acc)
        in
          lowerTuple cx (loop (0, types, []), ty)
        end
    | Ir.TString =>
        let val reg =
              B.call (cx, "copy", stringTy, "yack_copy_string", typed value)
        in
          { text = reg, ty = ty, const = false }
        end
    | Ir.TRecord (fields, _) =>
        let
          fun extract (index, fieldTy) =
            let val reg =
                  B.extractvalue (cx, "copyfield", llvmTy (#ty value),
                                  #text value, index)
            in
              copyValue cx ({ text = reg, ty = fieldTy, const = false }, fieldTy)
            end
          fun loop (index, remaining, acc) =
            case remaining of
              [] => List.rev acc
            | (name, fieldTy) :: rest =>
                loop (index + 1, rest,
                      (name, extract (index, fieldTy)) :: acc)
        in
          lowerRecord cx (loop (0, fields, []), ty)
        end
    | _ => value
    end

  fun copyValueSkipping (cx : LlvmCtx.t) (value, ty : Ir.ty, skip) =
    if List.null skip then copyValue cx (value, ty)
    else
      let
        fun skippedWhole index =
          List.exists (fn path => path = [index]) skip
        fun subPaths index =
          List.mapPartial
            (fn path =>
               case path of
                 head :: rest =>
                   if head = index andalso not (List.null rest) then SOME rest
                   else NONE
               | [] => NONE)
            skip
        fun copyField (index, fieldTy) =
          if skippedWhole index then
            { text = "zeroinitializer", ty = fieldTy, const = false }
          else
            let
              val reg =
                B.extractvalue (cx, "copyfield", llvmTy ty, #text value, index)
            in
              copyValueSkipping
                cx ({ text = reg, ty = fieldTy, const = false }, fieldTy,
                    subPaths index)
            end
        fun loopTuple (index, remaining, acc) =
          case remaining of
            [] => List.rev acc
          | fieldTy :: rest =>
              loopTuple (index + 1, rest, copyField (index, fieldTy) :: acc)
        fun loopRecord (index, remaining, acc) =
          case remaining of
            [] => List.rev acc
          | (name, fieldTy) :: rest =>
              loopRecord (index + 1, rest,
                          (name, copyField (index, fieldTy)) :: acc)
      in
        case ty of
          Ir.TTuple types => lowerTuple cx (loopTuple (0, types, []), ty)
        | Ir.TRecord (fields, _) =>
            lowerRecord cx (loopRecord (0, fields, []), ty)
        | _ => copyValue cx (value, ty)
      end
end
