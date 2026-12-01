structure LowerDrop =
struct
  fun typeNeedsDrop ty =
    case ty of
      Ir.TString => true
    | Ir.TArray _ => true
    | Ir.TMap _ => true
    | Ir.TFun _ => true
    | Ir.TClosure (Ir.Once, _, _) => false
    | Ir.TClosure (Ir.AtMost, _, _) => true
    | Ir.TTuple _ => true
    | Ir.TRecord (_, _) => true
    | Ir.TData (_, _, copy) => true
    | _ => false

  fun needsDrop ty =
    case ty of
      Ir.Int _ => false
    | Ir.Float _ => false
    | Ir.Bool => false
    | Ir.Unit => false
    | Ir.TBorrow _ => false
    | Ir.TToken => false
    | Ir.TResource => false
    | Ir.TString => true
    | Ir.TCPtr => false
    | Ir.TExternPtr _ => false
    | Ir.TArray _ => true
    | Ir.TMap _ => true
    | Ir.TFun _ => true

    | Ir.TClosure (Ir.Once, _, _) => false
    | Ir.TClosure (Ir.AtMost, _, _) => true
    | Ir.TTuple _ => true
    | Ir.TRecord (_, _) => true
    | Ir.TData (_, _, copy) => true

  fun shouldDrop (cx : LowerCtx.t) span =
    SpanTable.contains (#dropTable cx, span)

  fun partialSkip (cx : LowerCtx.t) span =
    SpanTable.lookup (#partialDropTable cx, span)

  fun isLinearData (cx : LowerCtx.t) name =
    case List.find (fn definition => #name definition = name)
           (!(#dataDefinitions cx)) of
      SOME definition => #linear definition
    | NONE => false

  fun rejectLinearDrop (cx : LowerCtx.t) (name, span, ty, skip) =
    let
      val reportOnce = LowerReport.reportOnce cx
      val key =
        "linear-drop:" ^ name ^ ":" ^
        Int.toString (#file (#start span)) ^ ":" ^
        Int.toString (#offset (#start span)) ^ ":" ^
        Ir.tyToString ty
    in
      case Ir.linearPaths (isLinearData cx) (ty, skip) of
        [] => ()
      | path :: _ =>

          case CaptureOrigins.find span of
            SOME origin =>
              let
                val {code, message, notes, hints} =
                  CaptureOrigins.diagnostic origin
              in
                reportOnce key code message (#useSpan origin) notes hints
              end
          | NONE =>
              reportOnce
                key
                "E0403"
                ("linear value `" ^ name ^ "` would be dropped implicitly")
                span
                [ "this instance has type `" ^ Ir.tyToString ty ^
                  "`, which holds a Linear value" ^
                  (if null path then ""
                   else " at field path " ^ Ir.pathToString path)
                , "generic code may drop a value of a type variable; a Linear \
                  \instantiation must be consumed exactly once instead"
                ]
                [ "consume the value explicitly in the generic function, or do \
                  \not instantiate it with a Linear type" ]
    end

  fun makeDrop (cx : LowerCtx.t) (name, span, ty) =
    ( case partialSkip cx span of
        SOME skip => rejectLinearDrop cx (name, span, ty, skip)
      | NONE =>
          if shouldDrop cx span then rejectLinearDrop cx (name, span, ty, [])
          else ()
    ; makeDrop' cx (name, span, ty) )

  and makeDrop' (cx : LowerCtx.t) (name, span, ty) =
    if not (needsDrop ty) then NONE
    else
      case ty of
        Ir.TData (_, _, true) =>
          SOME { name = name, ty = ty, skip = [], site = SOME span }
      | _ =>
          (case partialSkip cx span of
             SOME skip => SOME { name = name, ty = ty, skip = skip, site = SOME span }
           | NONE =>
               if shouldDrop cx span then
                 SOME { name = name, ty = ty, skip = [], site = SOME span }
               else NONE)

  fun makeParamDrop (cx : LowerCtx.t) (name, span, ty) =
    case ty of
      Ir.TData (_, _, true) =>
        if needsDrop ty then
          SOME { name = name, ty = ty, skip = [], site = SOME span }
        else NONE
    | _ => makeDrop cx (name, span, ty)

  fun patternVariables pattern =
    case pattern of
      Ast.PVar (name, span) => [(name, span)]
    | Ast.PWildcard _ => []
    | Ast.PInt _ => []
    | Ast.PBool _ => []
    | Ast.PString (_, rest, _) =>
        (case rest of
           SOME subpattern => patternVariables subpattern
         | NONE => [])
    | Ast.PBytes (_, rest, _) =>
        (case rest of
           SOME subpattern => patternVariables subpattern
         | NONE => [])
    | Ast.PConstructor (_, argument, _) =>
        (case argument of
           SOME subpattern => patternVariables subpattern
         | NONE => [])
    | Ast.PTuple (patterns, _) =>
        List.concat (List.map patternVariables patterns)
    | Ast.PRecord (fields, _) =>
        List.concat
          (List.map (fn (_, subpattern) =>
            patternVariables subpattern) fields)
    | Ast.POr _ => raise Fail "internal: POr after desugar"
end
