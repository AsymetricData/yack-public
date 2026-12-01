structure LowerTrace =
struct
  fun regionFreeType ty =
    case ty of
      Ir.Int _ => true
    | Ir.Float _ => true
    | Ir.Bool => true
    | Ir.Unit => true
    | Ir.TToken => true
    | Ir.TResource => true
    | Ir.TString => true
    | Ir.TCPtr => true
    | Ir.TExternPtr _ => true
    | Ir.TArray element => regionFreeType element
    | Ir.TMap _ => false
    | Ir.TTuple values => List.all regionFreeType values
    | Ir.TRecord (fields, _) =>
        List.all (fn (_, fieldTy) => regionFreeType fieldTy) fields
    | Ir.TData _ => false
    | Ir.TBorrow _ => false
    | Ir.TFun _ => true
    | Ir.TClosure _ => true

  fun exprType expression =
    case expression of
      Ir.IntLit (_, ty) => ty
    | Ir.FloatLit (_, ty) => ty
    | Ir.StringLit (_, ty) => ty
    | Ir.BoolLit _ => Ir.Bool
    | Ir.UnitLit => Ir.Unit
    | Ir.Var (_, ty, _) => ty
    | Ir.MakeClosure {ty, ...} => ty
    | Ir.Bin (_, _, _, ty, _) => ty
    | Ir.Neg (_, ty) => ty
    | Ir.Call (_, _, ty, _) => ty
    | Ir.If (_, _, _, ty) => ty
    | Ir.Let (_, body, _) => exprType body
    | Ir.Tuple (_, ty) => ty
    | Ir.Record (_, ty) => ty
    | Ir.Field (_, _, ty) => ty
    | Ir.TupleIndex (_, _, ty) => ty
    | Ir.RawField (_, _, ty) => ty
    | Ir.Ctor (_, _, _, ty, _) => ty
    | Ir.Match (_, _, ty) => ty
    | Ir.PrintString _ => Ir.Unit
    | Ir.StringBuiltin (_, _, ty, _) => ty
    | Ir.BytesBuiltin (_, _, ty, _) => ty
    | Ir.SysBuiltin (_, _, ty) => ty
    | Ir.ArrayBuiltin (_, _, ty, _) => ty
    | Ir.MapBuiltin (_, _, ty, _) => ty
    | Ir.Copy (_, ty) => ty
    | Ir.Borrow (_, _, ty) => ty
    | Ir.Closure (_, ty) => ty
    | Ir.ClosureRef (_, ty) => ty
    | Ir.Apply (_, _, ty) => ty
    | Ir.Reset (_, body) => exprType body
    | Ir.Release (_, body) => exprType body

  fun producerInfo expression =
    case expression of
      Ir.StringBuiltin (name, _, _, site) =>
        if LowerBuiltins.stringProduces name then (true, SOME site)
        else (false, NONE)
    | Ir.BytesBuiltin (name, _, _, site) =>
        if LowerBuiltins.bytesProducesString name then (true, SOME site)
        else if name = "bytes_from_string" then (true, NONE)
        else (false, NONE)
    | Ir.Bin ("^", _, _, _, site) => (true, SOME site)
    | Ir.Ctor (name, _, SOME _, _, site) =>
        if InlineData.isInline name then (false, NONE)
        else (true, SOME site)
    | Ir.ArrayBuiltin (name, _, _, siteRef) =>
        (case LowerBuiltins.arrayColor name of
           SOME LowerBuiltins.ArrayAlloc => (true, SOME siteRef)
         | SOME LowerBuiltins.ArrayAllocRooted => (true, SOME siteRef)
         | SOME LowerBuiltins.ArrayAllocUninit => (true, SOME siteRef)
         | _ => (false, NONE))
    | Ir.MapBuiltin (name, _, _, siteRef) =>
        if name = "map_new" orelse name = "map_keys" orelse
           name = "map_keys_borrow" then
          (true, SOME siteRef)
        else
          (name = "map_set" orelse name = "map_remove", NONE)
    | _ => (false, NONE)

  fun traced (cx : LowerCtx.t) kind span expression =
      let
        val traceCounter = #traceCounter cx
        val traceSites = #traceSites cx
        val id = !traceCounter
        val _ = traceCounter := id + 1
        val (allocates, siteRef) = producerInfo expression
        val inArena = !(#arenaDepth cx) > 0
        val _ =
          traceSites :=
            { id = id
            , span = span
            , function = !(#currentFunctionName cx)
            , line = Pos.line (#start span)
            , column = Pos.column (#start span)
            , kind = kind
            , scope =
                if inArena then "arena"
                else "function/root"
            , allocates = allocates
            , siteRef = siteRef
            , inArena = inArena
            , inline =
                (case expression of
                   Ir.Ctor (name, _, _, _, _) => InlineData.isInline name
                 | _ => false)
            , destination = ""
            , reason = ""
            } :: !traceSites
      in
        if not (Memory.traceEnabled ()) then expression
        else
      let
        val ty = exprType expression
        val label = kind ^ " @ " ^ Pos.toString (#start span)
        val enter =
          Ir.SysBuiltin
            ( "sys.trace_enter"
            , [ Ir.IntLit (Int64.fromInt id, Ir.Int 32)
              , Ir.StringLit (label, Ir.TString)
              ]
            , Ir.Unit
            )
        val leave =
          Ir.SysBuiltin ("sys.trace_leave", [], Ir.Unit)
        val valueName = "__yack_trace_value_" ^ Int.toString id
      in
        Ir.Let
          ( [ ("__yack_trace_enter_" ^ Int.toString id, Ir.Unit, enter)
            , (valueName, ty, expression)
            ]
          , Ir.Let
              ( [("__yack_trace_leave_" ^ Int.toString id, Ir.Unit, leave)]
              , Ir.Var (valueName, ty, NONE)
              , []
              )
          , []
          )
      end
      end

  fun destinationOf (cx : LowerCtx.t) (site : LowerCtx.traceSite) =
    if #inline site then
      ("inline", "option/result par valeur")
    else if not (#allocates site) then
      ("read", "lecture seule")
    else
      case #mode cx of
        Memory.Heap => ("heap", "mode heap")
      | Memory.Stack =>
          if #inArena site then
            ("arena", "bloc arena")
          else
            case #siteRef site of
              SOME siteRef =>
                (case Ir.baseSite (!siteRef) of
                   Ir.Current =>
                     ("activation", "local non échappant : région d'activation")
                 | Ir.Destination =>
                     ("destination", "résultat échappant : région destination")
                 | Ir.Root =>

                     ("closure-root",
                      "capture de fermeture : conteneur racine")
                 | Ir.NativeStack =>
                     ("stack", "pile native"))
            | NONE =>
                if String.isPrefix "map" (#kind site) then
                  ("owner", "écriture dans la région du conteneur")
                else if String.isPrefix "array" (#kind site) orelse
                        String.isSubstring "bytes_from_string" (#kind site)
                then ("root", "conteneur : racine (M3)")
                else ("root", "allocation racine non suivie")

  fun finishSite (cx : LowerCtx.t) (site : LowerCtx.traceSite) =
    let val (destination, reason) = destinationOf cx site
    in
      { id = #id site
      , span = #span site
      , function = #function site
      , line = #line site
      , column = #column site
      , kind = #kind site
      , scope = #scope site
      , allocates = #allocates site
      , siteRef = #siteRef site
      , inArena = #inArena site
      , inline = #inline site
      , destination = destination
      , reason = reason
      }
    end
end
