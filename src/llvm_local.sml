structure LlvmLocal =
struct
  open LlvmTypes
  structure B = LlvmBuild

  fun findLocal (cx : LlvmCtx.t) (locals : localEntry list) (name : string) =
    case List.find (fn entry => #name entry = name) locals of
      SOME entry => SOME (#value entry)
    | NONE => NONE

  fun findLocalAddress (cx : LlvmCtx.t) (locals : localEntry list)
      (name : string) =
    case List.find (fn entry => #name entry = name) locals of
      SOME entry =>
        (case #address entry of
           SOME slot => SOME (slot, #ty (#value entry))
         | NONE => NONE)
    | NONE => NONE

  fun allocStack (cx : LlvmCtx.t) (ty : Ir.ty) =
    let
      val slot = LlvmEmit.fresh cx "slot"
      val _ =
        LlvmEmit.hoistAlloca cx (slot ^ " = alloca " ^ storageTy ty)
    in
      slot
    end

  fun bindLocal (cx : LlvmCtx.t) (locals : localEntry list) (name : string)
      (value : value) =
    let
      val address =
        if not (isUnit (#ty value)) andalso
           StringSet.member (!(#addressTaken cx), name)
        then
          let
            val slot = allocStack cx (#ty value)
            val _ =
              B.store (cx, storageTy (#ty value), #text value, slot)
          in
            SOME slot
          end
        else NONE
    in
      { name = name, value = value, address = address } :: locals
    end

  fun ensureRegion (cx : LlvmCtx.t) =
    if not (#stackMode cx) then ()
    else
      B.regionEnsure (cx, !(#currentRegionArg cx), !(#currentDestArg cx))

  fun ensureRegionFor (cx : LlvmCtx.t) (region : string) =
    if (#stackMode cx) andalso !(#currentNeedsRegion cx) andalso
       region = !(#currentRegionArg cx)
    then ensureRegion cx
    else ()

  fun regionForSite (cx : LlvmCtx.t) (site : Ir.site) =
    case Ir.baseSite site of
      Ir.Current => !(#currentRegionArg cx)
    | Ir.Destination =>
        if not (List.null (!(#arenaMarks cx))) then !(#currentRegionArg cx)
        else !(#currentDestArg cx)

    | Ir.Root => "@yack_root_region"
    | Ir.NativeStack => !(#currentDestArg cx)

  fun allocStringForSite (cx : LlvmCtx.t) (site : Ir.site) (size : string) =
    let
      val memory =
        if not (#stackMode cx) then
          B.call (cx, "string.mem", "ptr", "yack_string_alloc", "i64 " ^ size)
        else if Ir.baseSite site = Ir.Root then

          B.call (cx, "string.mem", "ptr", "yack_root_alloc", "i64 " ^ size)
        else
          let
            val region = regionForSite cx site
            val _ = ensureRegionFor cx region
          in
            B.call (cx, "string.mem", "ptr", "yack_string_alloc_in",
                    "ptr " ^ region ^ ", i64 " ^ size)
          end
    in
      memory
    end

  fun arenaMark (cx : LlvmCtx.t) () =
    let

      val _ = ensureRegion cx
      val slot = allocStack cx (Ir.Int 64)
      val savedSlot = allocStack cx (Ir.TCPtr)
      val savedLargeSlot = allocStack cx (Ir.TCPtr)
      val mark =
        B.call (cx, "arena.mark", "i64", "yack_arena_mark",
                "ptr %region, ptr " ^ savedSlot ^ ", ptr " ^ savedLargeSlot)
    in
      B.store (cx, "i64", mark, slot);
      (#arenaMarks cx) := (slot, savedSlot, savedLargeSlot) ::
                           !(#arenaMarks cx)
    end

  fun arenaRelease (cx : LlvmCtx.t) () =
    case !(#arenaMarks cx) of
      [] => ()
    | (slot, savedSlot, savedLargeSlot) :: rest =>
        ( (#arenaMarks cx) := rest
        ; let val mark = B.load (cx, "arena.mark", "i64", slot)
          in
            B.callVoid (cx, "yack_arena_release",
                        "ptr %region, i64 " ^ mark ^ ", ptr " ^ savedSlot ^
                        ", ptr " ^ savedLargeSlot)
          end
        )

  fun registerDirty (cx : LlvmCtx.t) (dirtyValue : value, dirtyTy : Ir.ty) =
    case !(#arenaDirty cx) of
      [] => false
    | dirty :: _ =>
        let
          val text = #text dirtyValue
          val present =
            List.exists
              (fn (value, _) => #text value = text)
              (!dirty)
        in
          if present then true
          else
            ( dirty := (dirtyValue, dirtyTy) :: !dirty
            ; true
            )
        end

  fun enterArena (cx : LlvmCtx.t) () =
    (#arenaDirty cx) := ref [] :: !(#arenaDirty cx)

  fun irType (cx : LlvmCtx.t) (expression : Ir.expr) =
    case expression of
      Ir.IntLit (_, ty) => ty
    | Ir.FloatLit (_, ty) => ty
    | Ir.StringLit (_, ty) => ty
    | Ir.BoolLit _ => Ir.Bool
    | Ir.UnitLit => Ir.Unit
    | Ir.Var (_, ty, _) => ty
    | Ir.Bin (_, _, _, ty, _) => ty
    | Ir.Neg (_, ty) => ty
    | Ir.Call (_, _, ty, _) => ty
    | Ir.If (_, _, _, ty) => ty
    | Ir.Let (_, body, _) => irType cx body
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
    | Ir.MakeClosure {ty, ...} => ty
    | Ir.Apply (_, _, ty) => ty
    | Ir.Reset (_, body) => irType cx body
    | Ir.Release (_, body) => irType cx body

  fun safeLocalScope (cx : LlvmCtx.t) (expression : Ir.expr) =
    case expression of
      Ir.IntLit _ => true
    | Ir.FloatLit _ => true
    | Ir.StringLit _ => true
    | Ir.BoolLit _ => true
    | Ir.UnitLit => true
    | Ir.Var _ => true
    | Ir.Closure _ => true
    | Ir.ClosureRef _ => true
    | Ir.Bin (_, left, right, _, _) =>
        safeLocalScope cx left andalso safeLocalScope cx right
    | Ir.Neg (value, _) => safeLocalScope cx value
    | Ir.If (condition, thenBranch, elseBranch, _) =>
        safeLocalScope cx condition andalso
        safeLocalScope cx thenBranch andalso safeLocalScope cx elseBranch
    | Ir.Let (bindings, body, _) =>
        List.all (fn (_, _, value) => safeLocalScope cx value) bindings
        andalso safeLocalScope cx body
    | Ir.Tuple (values, _) => List.all (safeLocalScope cx) values
    | Ir.Record (fields, _) =>
        List.all (fn (_, value) => safeLocalScope cx value) fields
    | Ir.Field (base, _, _) => safeLocalScope cx base
    | Ir.TupleIndex (base, _, _) => safeLocalScope cx base
    | Ir.RawField (base, _, _) => safeLocalScope cx base
    | Ir.Ctor (_, _, argument, _, _) =>
        (case argument of
           SOME value => safeLocalScope cx value
         | NONE => true)
    | Ir.Match (scrutinee, branches, _) =>
        safeLocalScope cx scrutinee andalso
        List.all
          (fn (_, guard, body, _) =>
             (case guard of
                SOME condition => safeLocalScope cx condition
              | NONE => true) andalso safeLocalScope cx body)
          branches
    | Ir.StringBuiltin (_, arguments, _, _) =>
        List.all (fn (value, _) => safeLocalScope cx value) arguments
    | Ir.BytesBuiltin (_, arguments, _, _) =>
        List.all (fn (value, _) => safeLocalScope cx value) arguments
    | Ir.Copy (value, _) => safeLocalScope cx value
    | Ir.Borrow (_, value, _) => safeLocalScope cx value
    | _ => false

  fun letMarkNeeded (cx : LlvmCtx.t)
      (bindings : (string * Ir.ty * Ir.expr) list) (body : Ir.expr) =
    #stackMode cx andalso
    !(#currentNeedsRegion cx) andalso
    not (LowerEscape.hasPointers (irType cx body)) andalso
    List.exists
      (fn (_, ty, value) =>
         LowerEscape.hasPointers ty andalso safeLocalScope cx value)
      bindings andalso
    safeLocalScope cx body

  fun resultEscapes (cx : LlvmCtx.t) (ty : Ir.ty) =
    case ty of
      Ir.Int _ => false
    | Ir.Float _ => false
    | Ir.Bool => false
    | Ir.Unit => false
    | Ir.TToken => false
    | Ir.TResource => false
    | _ => true
end
