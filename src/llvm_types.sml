structure LlvmTypes =
struct
  val stringTy = "{ ptr, i64, i1 }"

  type value =
    { text : string
    , ty : Ir.ty
    , const : bool
    }

  type localEntry =
    { name : string
    , value : value
    , address : string option
    }

  datatype cleanup =
      CleanupDrop of value
    | CleanupFree of value

  fun llvmTy (Ir.Int width) = "i" ^ Int.toString width
    | llvmTy (Ir.Float 64) = "double"
    | llvmTy (Ir.Float 32) = "float"
    | llvmTy (Ir.Float _) = "float"
    | llvmTy Ir.Bool = "i1"
    | llvmTy Ir.Unit = "void"
    | llvmTy (Ir.TTuple types) =
        "{ " ^ String.concatWith ", " (List.map llvmTy types) ^ " }"
    | llvmTy (Ir.TRecord (fields, _)) =
        "{ " ^
        String.concatWith ", "
          (List.map (fn (_, ty) => llvmTy ty) fields) ^
        " }"
    | llvmTy (Ir.TData (name, _, _)) =
        if InlineData.isInline name then inlineStructTy name else "ptr"
    | llvmTy (Ir.TBorrow (Ir.TString, _)) = stringTy
    | llvmTy (Ir.TBorrow _) = "ptr"
    | llvmTy Ir.TToken = "i8"
    | llvmTy Ir.TResource = "i8"
    | llvmTy Ir.TString = stringTy
    | llvmTy Ir.TCPtr = "ptr"
    | llvmTy (Ir.TExternPtr _) = "ptr"
    | llvmTy (Ir.TArray _) = "ptr"
    | llvmTy (Ir.TMap _) = "ptr"
    | llvmTy (Ir.TFun _) = "ptr"

    | llvmTy (Ir.TClosure _) = "ptr"

  and inlineStructTy name =
    "{ i32, i1" ^
    String.concat
      (List.map
         (fn Ir.Unit => ", i8" | ty => ", " ^ llvmTy ty)
         (InlineData.payloadTypes name)) ^
    " }"

  fun abiParameterTy (Ir.Int 8) = "i8 signext"
    | abiParameterTy (Ir.Int 16) = "i16 signext"
    | abiParameterTy ty = llvmTy ty

  fun abiResultTy (Ir.Int 8) = "signext i8"
    | abiResultTy (Ir.Int 16) = "signext i16"
    | abiResultTy ty = llvmTy ty

  fun abiArgument (Ir.Int 8) text = "i8 signext " ^ text
    | abiArgument (Ir.Int 16) text = "i16 signext " ^ text
    | abiArgument ty text = llvmTy ty ^ " " ^ text

  fun storageTy Ir.Unit = "i8"
    | storageTy ty = llvmTy ty

  fun mapEntryTy valueTy =
    "{ i32, " ^ stringTy ^ ", " ^ storageTy valueTy ^ " }"

  fun isUnit (Ir.Unit) = true
    | isUnit _ = false

  fun boxedBorrowType ty =
    case ty of
      Ir.TData (name, _, _) => not (InlineData.isInline name)
    | Ir.TArray _ => true
    | Ir.TMap _ => true
    | _ => false

  fun dataParam (name, text) =
    (if InlineData.isInline name then inlineStructTy name else "ptr") ^
    " " ^ text

  fun floatText value =
    String.translate
      (fn #"E" => "e"
        | #"~" => "-"
        | ch => Char.toString ch)
      (Real.fmt (StringCvt.SCI (SOME 17)) value)

  fun typed (value : value) =
    if isUnit (#ty value) then "i8 0"
    else llvmTy (#ty value) ^ " " ^ #text value
end
