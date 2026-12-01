structure LlvmFunction =
struct
  open LlvmTypes
  structure B = LlvmBuild

  fun borrowRootName (Ir.Var (name, _, _)) = SOME name
    | borrowRootName (Ir.Field (base, _, _)) = borrowRootName base
    | borrowRootName (Ir.TupleIndex (base, _, _)) = borrowRootName base
    | borrowRootName (Ir.RawField (base, _, _)) = borrowRootName base
    | borrowRootName _ = NONE

  fun collectBorrowRoots expression =
    let
      val names = StringSet.create 64
      fun add name = ignore (StringSet.insert (names, name))
      fun walkOption value =
        case value of
          SOME inner => walk inner
        | NONE => ()
      and walk expression =
        case expression of
          Ir.IntLit _ => ()
        | Ir.FloatLit _ => ()
        | Ir.StringLit _ => ()
        | Ir.BoolLit _ => ()
        | Ir.UnitLit => ()
        | Ir.Var _ => ()
        | Ir.Reset (_, body) => walk body
        | Ir.Release (_, body) => walk body
        | Ir.Bin (_, left, right, _, _) => (walk left; walk right)
        | Ir.Neg (operand, _) => walk operand
        | Ir.Call (_, arguments, _, _) => List.app walk arguments
        | Ir.If (condition, thenBranch, elseBranch, _) =>
            (walk condition; walk thenBranch; walk elseBranch)
        | Ir.Let (bindings, body, _) =>
            ( List.app (fn (_, _, value) => walk value) bindings
            ; walk body
            )
        | Ir.Tuple (values, _) => List.app walk values
        | Ir.Record (fields, _) =>
            List.app (fn (_, value) => walk value) fields
        | Ir.Field (base, _, _) => walk base
        | Ir.TupleIndex (base, _, _) => walk base
        | Ir.RawField (base, _, _) => walk base
        | Ir.Ctor (_, _, argument, _, _) => walkOption argument
        | Ir.Match (scrutinee, branches, _) =>
            ( walk scrutinee
            ; List.app
                (fn (_, guard, body, _) =>
                   (walkOption guard; walk body))
                branches
            )
        | Ir.PrintString (value, _) => walk value
        | Ir.StringBuiltin (_, arguments, _, _) =>
            List.app (fn (value, _) => walk value) arguments
        | Ir.BytesBuiltin (_, arguments, _, _) =>
            List.app (fn (value, _) => walk value) arguments
        | Ir.SysBuiltin (_, arguments, _) => List.app walk arguments
        | Ir.ArrayBuiltin (_, arguments, _, _) => List.app walk arguments
        | Ir.MapBuiltin (_, arguments, _, _) =>
            List.app (fn (value, _) => walk value) arguments
        | Ir.Copy (value, _) => walk value
        | Ir.Borrow (_, operand, _) =>
            ( (case borrowRootName operand of
                 SOME name => add name
               | NONE => ())
            ; walk operand
            )
        | Ir.Closure _ => ()
        | Ir.ClosureRef _ => ()
        | Ir.MakeClosure {captures, ...} => List.app walk captures
        | Ir.Apply (callee, arguments, _) =>
            ( walk callee ; List.app walk arguments )
    in
      walk expression;
      names
    end

  fun lowerFunctionWith (cx : LlvmCtx.t) = let
  val fresh = LlvmEmit.fresh cx
  val freshLabel = LlvmEmit.freshLabel cx

  fun lowerTailExpr functionDrops safeNames locals expression =
    LlvmTail.lowerExprWith cx functionDrops safeNames locals expression
  val coerce = LlvmOp.coerce cx
  val dropValueSkipping = LlvmDrop.dropValueSkipping cx
  val findLocal = LlvmLocal.findLocal cx
  val bindLocal = LlvmLocal.bindLocal cx
  val allocStack = LlvmLocal.allocStack cx
  val currentRegionArg = #currentRegionArg cx
  val currentDestArg = #currentDestArg cx
  val currentFunctionName = #currentFunctionName cx
  val currentIsRecursive = #currentIsRecursive cx
  val currentNeedsRegion = #currentNeedsRegion cx
  val addressTaken = #addressTaken cx
  val selfLoop = #selfLoop cx
  val stackPlan = #stackPlan cx
  val stackMode = #stackMode cx
  val inEntryBlock = #inEntryBlock cx
  val hasDynamicAlloca = #hasDynamicAlloca cx

fun lowerFunction
      ({ sourceName, name, params, result, recursive, body, drops,
         borrowed = _ } : Ir.funDef) =
  let
    fun parameterType (Ir.Unit) = "i8"
      | parameterType ty = llvmTy ty
    val indexedParams =
      ListPair.zip
        (List.tabulate (List.length params, fn i => i), params)
    val parametersText =
      String.concatWith ", "
        (List.map
           (fn (index, (_, ty)) =>
             parameterType ty ^ " %arg" ^ Int.toString index)
           indexedParams)
    val allParameters =
      if not stackMode then parametersText
      else if parametersText = "" then "ptr %region, ptr %dest"
      else "ptr %region, ptr %dest, " ^ parametersText
    val functionNeedsRegion =
      (not stackMode) orelse StackPlan.needsRegion stackPlan name

    val functionRegionUnused =
      stackMode andalso StackPlan.regionUnused stackPlan name

    val loopLabel =
      if recursive andalso LlvmTail.tailCallsSelf (name, body) then
        SOME (freshLabel "loop")
      else NONE
    val loopBackedge = if Option.isSome loopLabel then freshLabel "loop.backedge" else ""

    val _ = (#arenaMarks cx) := []
    val _ = inEntryBlock := false
    val _ = hasDynamicAlloca := false
    val _ = (#entryAllocas cx) := []

    val _ = B.raw (cx, "define " ^ llvmTy result ^ " @" ^ name ^
                       "(" ^ allParameters ^ ") {")
    val _ = B.label (cx, "entry")
    val _ =
      if stackMode andalso not functionRegionUnused then

        B.regionClear (cx, "%region")
      else ()
    val loopInfo =
      case loopLabel of
        NONE => NONE
      | SOME label =>
          let
            val slots =
              List.map
                (fn (_, ty) => if isUnit ty then NONE else SOME (allocStack ty))
                params
            val phis = List.tabulate (List.length params, fn _ => fresh "loop.arg")
            val nexts = List.tabulate (List.length params, fn _ => fresh "loop.next")
            fun phiLine ((index, (_, ty)), (phi, next)) =
              if isUnit ty then NONE
              else
                SOME (phi ^ " = phi " ^ llvmTy ty ^
                      " [ %arg" ^ Int.toString index ^ ", %entry ], [ " ^
                      next ^ ", %" ^ loopBackedge ^ " ]")
            val lines =
              List.map phiLine
                (ListPair.zip (indexedParams, ListPair.zip (phis, nexts)))
          in
            B.br (cx, label);
            B.label (cx, label);

            List.app (fn SOME line => B.raw (cx, line) | NONE => ()) lines;

            let
              val stackReg =
                B.call (cx, "loop.stack", "ptr", "llvm.stacksave", "")
            in

              if stackMode andalso functionNeedsRegion andalso
                 not functionRegionUnused
              then B.regionClear (cx, "%region")
              else ();
              SOME (label, slots, phis, nexts, stackReg)
            end
          end
    val _ = currentRegionArg := "%region"
    val _ = currentDestArg := "%dest"
    val _ = currentFunctionName := name
    val _ = currentIsRecursive := recursive
    val _ = currentNeedsRegion := functionNeedsRegion
    val _ = addressTaken := collectBorrowRoots body
    fun parameterValue (index, ty) =
      if isUnit ty then ""
      else
        case loopInfo of
          SOME (_, _, phis, _, _) => List.nth (phis, index)
        | NONE => "%arg" ^ Int.toString index
    fun addParameter ((index, (paramName, ty)), locals) =
      bindLocal locals paramName
        { text = parameterValue (index, ty)
        , ty = ty
        , const = false
        }
    val locals =
      List.foldl
        (fn (entry, locals) => addParameter (entry, locals))
        []
        indexedParams
    val safeNames = List.map (fn (name, _) => name) params
    val _ =
      selfLoop :=
        (case loopInfo of
          NONE => NONE
        | SOME (_, slots, _, _, stackReg) =>
            SOME
              (fn arguments =>
                 let
                   fun storeArgument (argument, ((_, ty), slot)) =
                     case slot of
                       NONE => ()
                     | SOME destination =>
                         let val value = coerce (argument, ty) in
                           B.store (cx, llvmTy ty, #text value, destination)
                         end
                 in
                   List.app storeArgument
                     (ListPair.zip
                        (arguments, ListPair.zip (params, slots)));
                   B.callVoid (cx, "llvm.stackrestore", "ptr " ^ stackReg);
                   B.br (cx, loopBackedge)
                 end))
    val (bodyValue, tailReturned, dropsHandled) =
      lowerTailExpr drops safeNames locals body
    val _ =
      if tailReturned orelse dropsHandled then ()
      else
        List.app
          (fn {name, ty, skip, ...} =>
            case findLocal locals name of
              SOME bound => dropValueSkipping (bound, ty, skip)
            | NONE => ())
          drops
  in
    if tailReturned then ()
    else
      ( if stackMode andalso functionNeedsRegion then
          B.callVoid (cx, "yack_region_destroy", "ptr %region")
        else ()
      ; if isUnit result then
          B.retVoid cx
        else
          B.ret (cx, llvmTy result, #text (coerce (bodyValue, result)))
      );
    (case loopInfo of
       NONE => ()
     | SOME (label, slots, _, nexts, _) =>
         let

           fun loadNext ((_, ty), (slot, next)) =
             case slot of
               NONE => ()
             | SOME source =>
                 B.raw (cx, next ^ " = load " ^ llvmTy ty ^ ", ptr " ^ source)
         in
           B.label (cx, loopBackedge);
           List.app loadNext
             (ListPair.zip (params, ListPair.zip (slots, nexts)));
           B.br (cx, label)
         end);

    B.raw (cx, "}");

    LlvmEmit.flushEntryAllocas cx
  end

  in (lowerFunction,
      LlvmDataFns.generateDropFunction cx,
      LlvmDataFns.generateOwnerDropFunction cx,
      LlvmDataFns.generateCopyFunction cx,
      LlvmDataFns.generateRootFunction cx,
      LlvmDataFns.generateStoreFunction cx) end
end
