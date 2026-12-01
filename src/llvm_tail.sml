structure LlvmTail =
struct
  open LlvmTypes
  structure B = LlvmBuild

  fun tailPositions expression =
    case expression of
      Ir.Let (_, body, _) => [body]
    | Ir.If (_, thenBranch, elseBranch, _) => [thenBranch, elseBranch]
    | Ir.Match (_, branches, _) =>
        List.map (fn (_, _, body, _) => body) branches
    | Ir.Reset (_, body) => [body]
    | Ir.Release (_, body) => [body]
    | _ => []

  fun tailCallsSelf (self, expression) =
    case expression of
      Ir.Call (name, _, _, _) => name = self
    | _ =>
        List.exists
          (fn inner => tailCallsSelf (self, inner))
          (tailPositions expression)

  fun lowerExprWith (cx : LlvmCtx.t) = let
  val freshLabel = LlvmEmit.freshLabel cx
  val lowerExpr = LlvmCtx.lowerExpr cx
  val allocStack = LlvmLocal.allocStack cx
  val bindLocal = LlvmLocal.bindLocal cx
  val findLocal = LlvmLocal.findLocal cx
  val coerce = LlvmValue.coerce cx
  val dropValue = LlvmDrop.dropValue cx
  val freeIfHeap = LlvmDrop.freeIfHeap cx
  val currentFunctionName = !(#currentFunctionName cx)
  val currentIsRecursive = #currentIsRecursive cx
  val currentNeedsRegion = #currentNeedsRegion cx
  val selfLoop = #selfLoop cx
  val stackMode = #stackMode cx
  val dropValueSkipping = LlvmDrop.dropValueSkipping cx
  val testPattern = LlvmMatch.testPattern cx
  val canTailCall = fn () => not (!(#hasDynamicAlloca cx))
  val irType = LlvmLocal.irType cx
  val safeLocalScope = LlvmLocal.safeLocalScope cx

fun scalarType ty =
  case ty of
    Ir.Int _ => true
  | Ir.Float _ => true
  | Ir.Bool => true
  | Ir.Unit => true
  | Ir.TToken => true
  | Ir.TResource => true
  | _ => false

fun scalarLoadType (Ir.TExternPtr _) = true
  | scalarLoadType ty = scalarType ty orelse ty = Ir.TCPtr

fun pointerFreeType ty =
  case ty of
    Ir.TFun _ => true

  | Ir.TClosure _ => false
  | Ir.TTuple values => List.all pointerFreeType values
  | Ir.TRecord (fields, _) => List.all (fn (_, t) => pointerFreeType t) fields
  | Ir.TData (name, _, _) =>
      InlineData.isInlineTy ty andalso
      List.all pointerFreeType (InlineData.payloadTypes name)
  | _ => scalarType ty

fun safeTailType ty =
  case ty of
    Ir.TBorrow _ => false
  | Ir.Int _ => true
  | Ir.Float _ => true
  | Ir.Bool => true
  | Ir.Unit => true
  | Ir.TToken => true
  | Ir.TResource => true
  | Ir.TString => true
  | Ir.TCPtr => true
  | Ir.TExternPtr _ => true
  | Ir.TArray _ => true

  | Ir.TMap element => safeTailType element

  | Ir.TFun _ => true

  | Ir.TClosure _ => false
  | Ir.TData (_, _, copy) => not copy
  | Ir.TTuple values => List.all safeTailType values
  | Ir.TRecord (fields, _) =>
      List.all (fn (_, fieldTy) => safeTailType fieldTy) fields

fun isSafeName (safeNames, name) =
  List.exists (fn candidate => candidate = name) safeNames

fun patternNames pattern =
  case pattern of
    Ir.PVar (name, _) => [name]
  | Ir.PWildcard => []
  | Ir.PBool _ => []
  | Ir.PInt _ => []
  | Ir.PString (_, rest, _) =>
      (case rest of
         SOME subpattern => patternNames subpattern
       | NONE => [])
  | Ir.PBytes (_, rest, _) =>
      (case rest of
         SOME subpattern => patternNames subpattern
       | NONE => [])
  | Ir.PTuple (patterns, _) =>
      List.concat (List.map patternNames patterns)
  | Ir.PRecord (fields, _) =>
      List.concat
        (List.map (fn (_, subpattern) => patternNames subpattern) fields)
  | Ir.PCtor (_, _, argument, _) =>
      (case argument of
         SOME subpattern => patternNames subpattern
       | NONE => [])

fun boxedViewType ty =
  case ty of
    Ir.TBorrow (inner, false) => boxedViewType inner
  | Ir.TBorrow (_, true) => false
  | Ir.TData (name, _, _) => not (InlineData.isInline name)
  | Ir.TString => true
  | Ir.TArray _ => true
  | Ir.TMap _ => true
  | _ => false

fun boxedPatternNames pattern =
  case pattern of
    Ir.PVar (name, ty) => if boxedViewType ty then [name] else []
  | Ir.PTuple (patterns, _) =>
      List.concat (List.map boxedPatternNames patterns)
  | Ir.PRecord (fields, _) =>
      List.concat
        (List.map (fn (_, subpattern) => boxedPatternNames subpattern) fields)
  | Ir.PCtor (_, _, SOME subpattern, _) => boxedPatternNames subpattern
  | _ => []

fun withoutNames (names, roots) =
  List.filter
    (fn root => not (List.exists (fn name => name = root) names))
    roots

fun rootArgument roots expression =
  case expression of
    Ir.Var (_, Ir.TBorrow (_, true), _) => false
  | Ir.Var (name, _, _) => isSafeName (roots, name)
  | _ => false

fun rootScrutinee roots expression =
  case expression of
    Ir.Var (name, Ir.TBorrow (_, false), _) => isSafeName (roots, name)
  | _ => false

fun safeTailArgument roots safeNames expression =
  let
    val safe = safeTailArgument roots safeNames
    fun safeOrRoot value = rootArgument roots value orelse safe value
  in
  case expression of
    Ir.IntLit _ => true
  | Ir.FloatLit _ => true
  | Ir.StringLit _ => true
  | Ir.BoolLit _ => true
  | Ir.UnitLit => true
  | Ir.Var (name, ty, _) =>
      scalarType ty orelse pointerFreeType ty orelse
      (safeTailType ty andalso isSafeName (safeNames, name))
  | Ir.Bin ("^", _, _, ty, _) =>
      safeTailType ty
  | Ir.Bin (_, _, _, ty, _) => scalarType ty
  | Ir.Neg (_, ty) => scalarType ty
  | Ir.If (condition, thenBranch, elseBranch, _) =>
      safe condition andalso safe thenBranch andalso safe elseBranch
  | Ir.Let (bindings, body, _) =>
      let

        fun extend ((name, _, value), (names, currentRoots)) =
          let
            val safeValue = safeTailArgument currentRoots names value
            val names = if safeValue then name :: names else names
            val currentRoots = withoutNames ([name], currentRoots)
          in
            (names, currentRoots)
          end
        val (extended, extendedRoots) =
          List.foldl extend (safeNames, roots) bindings
      in
        safeTailArgument extendedRoots extended body
      end
  | Ir.Match (scrutinee, branches, _) =>
      safe scrutinee andalso
      List.all
        (fn (pattern, guard, body, _) =>
          (case guard of
             NONE => true
           | SOME condition => safe condition) andalso

          safeTailArgument
            (withoutNames (patternNames pattern, roots))
            (if safe scrutinee then patternNames pattern @ safeNames
             else safeNames)
            body)
        branches
  | Ir.Call (name, arguments, ty, escapes) =>
      if pointerFreeType ty then true
      else
        !escapes andalso safeTailType ty andalso
        let

          fun check (index, remaining) =
            case remaining of
              [] => true
            | argument :: rest =>
                (not (LowerEscape.calleeDepends (name, index)) orelse
                 safeOrRoot argument) andalso
                check (index + 1, rest)
        in
          check (0, arguments)
        end
  | Ir.Ctor (_, _, argument, _, siteRef) =>
      Ir.baseSite (!siteRef) = Ir.Destination andalso
      (case argument of
         NONE => true
       | SOME value => safe value)
  | Ir.Tuple (values, _) => List.all safe values
  | Ir.Record (fields, _) =>
      List.all (fn (_, value) => safe value) fields
  | Ir.Field (base, _, ty) =>
      safe base orelse scalarLoadType ty orelse pointerFreeType ty
  | Ir.TupleIndex (base, _, ty) =>
      safe base orelse scalarLoadType ty orelse pointerFreeType ty
  | Ir.RawField (base, _, ty) =>
      safe base orelse scalarLoadType ty orelse pointerFreeType ty
  | Ir.Copy (value, _) => safe value
  | Ir.StringBuiltin (name, arguments, ty, _) =>
      if LowerBuiltins.stringProduces name then safeTailType ty
      else
        safeTailType ty andalso
        List.all (fn (value, _) => safeOrRoot value) arguments
  | Ir.ClosureRef _ => true
  | _ => false
  end

fun safeTailBinding roots safeNames (_, _, value) =
  case value of
    Ir.ArrayBuiltin (name, _, _, _) =>
      name = "array_new" orelse
      name = "array_make" orelse
      name = "array_make_uninit" orelse
      name = "array_kernel_new"
  | Ir.StringBuiltin _ => true

  | Ir.BytesBuiltin (name, _, _, _) =>
      LowerBuiltins.bytesProducesString name orelse
      name = "yack__yack_bytes_to_string" orelse
      name = "yack__yack_bytes_to_string_range"
  | _ => safeTailArgument roots safeNames value

fun emitLocalDrops (locals, drops) =
  List.app
    (fn {name, ty, skip, ...} =>
      case findLocal locals name of
        SOME value => dropValueSkipping (value, ty, skip)
      | NONE => ())
    drops

fun shadowsDrops (names, drops) =
  List.exists
    (fn name =>
      List.exists (fn {name = dropped, ...} => name = dropped) drops)
    names

fun expressionMentions names expression =
  let
    fun inList expressions = List.exists loop expressions
    and loop expr =
      case expr of
        Ir.IntLit _ => false
      | Ir.FloatLit _ => false
      | Ir.StringLit _ => false
      | Ir.BoolLit _ => false
      | Ir.UnitLit => false
      | Ir.Reset (_, body) => loop body
      | Ir.Release (_, body) => loop body
      | Ir.Closure _ => false
      | Ir.ClosureRef _ => false
      | Ir.MakeClosure {captures, ...} => inList captures
      | Ir.Var (name, _, _) =>
          List.exists (fn candidate => candidate = name) names
      | Ir.Bin (_, left, right, _, _) => loop left orelse loop right
      | Ir.Neg (value, _) => loop value
      | Ir.Call (_, arguments, _, _) => inList arguments
      | Ir.If (condition, thenBranch, elseBranch, _) =>
          loop condition orelse loop thenBranch orelse loop elseBranch
      | Ir.Let (bindings, body, _) =>
          List.exists (fn (_, _, value) => loop value) bindings orelse
          loop body
      | Ir.Tuple (values, _) => inList values
      | Ir.Record (fields, _) =>
          List.exists (fn (_, value) => loop value) fields
      | Ir.Field (base, _, _) => loop base
      | Ir.TupleIndex (base, _, _) => loop base
      | Ir.RawField (base, _, _) => loop base
      | Ir.Ctor (_, _, NONE, _, _) => false
      | Ir.Ctor (_, _, SOME value, _, _) => loop value
      | Ir.Match (scrutinee, branches, _) =>
          loop scrutinee orelse
          List.exists
            (fn (_, guard, body, _) =>
              (case guard of
                 SOME condition => loop condition
               | NONE => false) orelse
              loop body)
            branches
      | Ir.PrintString (value, _) => loop value
      | Ir.StringBuiltin (_, arguments, _, _) =>
          List.exists (fn (value, _) => loop value) arguments
      | Ir.BytesBuiltin (_, arguments, _, _) =>
          List.exists (fn (value, _) => loop value) arguments
      | Ir.SysBuiltin (_, arguments, _) => inList arguments
      | Ir.ArrayBuiltin (_, arguments, _, _) => inList arguments
      | Ir.MapBuiltin (_, arguments, _, _) =>
          List.exists (fn (value, _) => loop value) arguments
      | Ir.Copy (value, _) => loop value
      | Ir.Borrow (_, value, _) => loop value
      | Ir.Apply (callee, arguments, _) => loop callee orelse inList arguments
  in
    loop expression
  end

fun mayOwnMemory ty =
  case ty of
    Ir.TString => true
  | Ir.TArray _ => true
  | Ir.TMap _ => true
  | Ir.TData _ => true
  | Ir.TTuple types => List.exists mayOwnMemory types
  | Ir.TRecord (fields, _) =>
      List.exists (fn (_, fieldTy) => mayOwnMemory fieldTy) fields
  | _ => false

fun dropOwnsMemory ({ ty, skip, ... } : Ir.drop) =
  let
    fun owns (ty, skips) =
      if List.exists List.null skips then false
      else if List.null skips then mayOwnMemory ty
      else
        let
          fun under index =
            List.mapPartial
              (fn (head :: rest) => if head = index then SOME rest else NONE
                | [] => NONE)
              skips
          fun anyField (_, []) = false
            | anyField (index, fieldTy :: rest) =
                owns (fieldTy, under index) orelse anyField (index + 1, rest)
        in
          case ty of
            Ir.TRecord (fields, _) => anyField (0, List.map #2 fields)
          | Ir.TTuple types => anyField (0, types)
          | _ => mayOwnMemory ty
        end
  in
    owns (ty, skip)
  end

fun plainValue ty =
  case ty of
    Ir.Int _ => true
  | Ir.Float _ => true
  | Ir.Bool => true
  | Ir.Unit => true
  | Ir.TTuple types => List.all plainValue types
  | Ir.TRecord (fields, _) => List.all (fn (_, fieldTy) => plainValue fieldTy) fields
  | _ => false

fun knownType expression =
  case expression of
    Ir.IntLit (_, ty) => SOME ty
  | Ir.FloatLit (_, ty) => SOME ty
  | Ir.BoolLit _ => SOME Ir.Bool
  | Ir.UnitLit => SOME Ir.Unit
  | Ir.Var (_, ty, _) => SOME ty
  | Ir.Bin (_, _, _, ty, _) => SOME ty
  | Ir.Neg (_, ty) => SOME ty
  | Ir.Call (_, _, ty, _) => SOME ty
  | Ir.Field (_, _, ty) => SOME ty
  | Ir.TupleIndex (_, _, ty) => SOME ty
  | Ir.RawField (_, _, ty) => SOME ty
  | Ir.StringBuiltin (_, _, ty, _) => SOME ty
  | Ir.ArrayBuiltin (_, _, ty, _) => SOME ty
  | Ir.MapBuiltin (_, _, ty, _) => SOME ty
  | Ir.SysBuiltin (_, _, ty) => SOME ty
  | _ => NONE

fun safeAfterDrops names expression =
  not (expressionMentions names expression) orelse
  (case knownType expression of
     SOME ty => plainValue ty
   | NONE => false) orelse
  (case expression of
     Ir.StringBuiltin (name, _, _, _) => LowerBuiltins.stringProduces name
   | Ir.Record (fields, _) =>
       List.all (fn (_, field) => safeAfterDrops names field) fields
   | Ir.Tuple (items, _) => List.all (safeAfterDrops names) items
   | Ir.Ctor (_, _, SOME argument, _, _) => safeAfterDrops names argument
   | _ => false)

fun expressionConsumes name expression =
  let
    fun inList expressions = List.exists loop expressions
    and loop expr =
      case expr of
        Ir.Var (candidate, _, _) => candidate = name
      | Ir.Ctor (_, _, NONE, _, _) => false
      | Ir.Ctor (_, _, SOME value, _, _) => loop value
      | Ir.Tuple (values, _) => inList values
      | Ir.Record (fields, _) =>
          List.exists (fn (_, value) => loop value) fields
      | Ir.Bin ("^", left, right, _, _) => loop left orelse loop right
      | _ => false
  in
    loop expression
  end

fun lowerTailExprWith pendingDrops safeNames roots locals expression =
  case expression of
    Ir.Reset (_, body) =>
      lowerTailExprWith pendingDrops safeNames roots locals body
  | Ir.Release (key, body) =>
      let
        val _ =
          case List.find (fn (name, _) => name = key)
                 (!(#reuseTokens cx)) of
            SOME (_, token) => freeIfHeap token
          | NONE => ()
      in
        lowerTailExprWith pendingDrops safeNames roots locals body
      end
  | Ir.Call (name, arguments, resultTy, _) =>
      let
        fun consumedByArguments drop =
          let val dropped = #name drop in
            List.exists (fn argument => expressionConsumes dropped argument)
              arguments
            andalso
            not
              (List.exists
                 (fn argument =>
                   expressionMentions [dropped] argument andalso
                   not (expressionConsumes dropped argument))
                 arguments)
          end
        val remainingDrops =
          List.filter (fn drop => not (consumedByArguments drop)) pendingDrops
        val pendingNames =
          List.map #name
            (List.filter dropOwnsMemory remainingDrops)
        val usesDroppedArgument =
          List.exists (fn argument => not (safeAfterDrops pendingNames argument))
            arguments
      in
      if !currentIsRecursive andalso
         name = currentFunctionName andalso
         not usesDroppedArgument andalso
         List.all
           (fn argument =>
             rootArgument roots argument orelse
             safeTailArgument roots safeNames argument)
           arguments then
        let
          val lowered = List.map (lowerExpr locals) arguments
          val _ = emitLocalDrops (locals, remainingDrops)
          val _ =
            if stackMode andalso !currentNeedsRegion then
              B.callVoid (cx, "yack_region_destroy", "ptr %region")
            else ()
        in

          let
            val loop = !selfLoop
          in
          (case loop of
             SOME emitLoop => emitLoop lowered
           | NONE =>

               raise Fail ("internal: self tail call in `" ^ name ^
                           "` without a loop header; " ^
                           "LlvmTail.tailPositions misses this form"));
          ( { text = "", ty = Ir.Unit, const = true }
          , true
          , true
          )
          end
        end
      else (lowerExpr locals expression, false, false)
      end
  | Ir.Let (bindings, body, drops) =>
      let
        val shadowed =
          List.exists
            (fn (name, _, _) => shadowsDrops ([name], pendingDrops))
            bindings
      in
        if shadowed then
          (lowerExpr locals expression, false, false)
        else
          let
            val useMark = LlvmLocal.letMarkNeeded cx bindings body
            val markSlot =
              if useMark then SOME (allocStack (Ir.Int 64)) else NONE
            val savedSlot = if useMark then SOME (B.allocaEntry (cx, "let.saved", "ptr")) else NONE
            val savedLargeSlot =
              if useMark then
                SOME (B.allocaEntry (cx, "let.saved.large", "ptr"))
              else NONE
            val _ =
              case (markSlot, savedSlot, savedLargeSlot) of
                (SOME slot, SOME saved, SOME savedLarge) =>
                  let val mark =
                        B.call (cx, "let.mark", "i64", "yack_region_mark",
                                "ptr %region, ptr " ^ saved ^ ", ptr " ^
                                savedLarge)
                  in
                    B.store (cx, "i64", mark, slot)
                  end
              | _ => ()
            fun bindOne ((name, _, valueExpr), environment) =
              bindLocal environment name (lowerExpr environment valueExpr)
            val extended = List.foldl bindOne locals bindings

            val extendedRoots = withoutNames (List.map #1 bindings, roots)
            fun addSafe (binding as (name, _, _), names) =
              if safeTailBinding extendedRoots safeNames binding then
                name :: names
              else names
            val extendedSafeNames = List.foldl addSafe safeNames bindings
            val (value, returned, handled) =
              lowerTailExprWith
                (drops @ pendingDrops) extendedSafeNames extendedRoots
                extended body
            val _ =
              if returned orelse handled then ()
              else emitLocalDrops (extended, drops @ pendingDrops)
            val _ =
              if returned then ()
              else
                case (markSlot, savedSlot, savedLargeSlot) of
                  (SOME slot, SOME saved, SOME savedLarge) =>
                    let val mark = B.load (cx, "let.mark", "i64", slot)
                    in
                      B.callVoid (cx, "yack_region_release",
                                  "ptr %region, i64 " ^ mark ^ ", ptr " ^ saved ^
                                  ", ptr " ^ savedLarge)
                    end
                | _ => ()
          in
            (value, returned, true)
          end
      end
  | Ir.If (condition, thenBranch, elseBranch, resultTy) =>
      let
        val conditionValue =
          coerce (lowerExpr locals condition, Ir.Bool)
        val thenLabel = freshLabel "if.then"
        val elseLabel = freshLabel "if.else"
        val joinLabel = freshLabel "if.join"
        val slot =
          if isUnit resultTy then NONE else SOME (allocStack resultTy)
        val _ =
          B.condBr (cx, #text conditionValue, thenLabel, elseLabel)
        val _ = B.label (cx, thenLabel)
        val (thenValue, thenReturned, thenHandled) =
          lowerTailExprWith pendingDrops safeNames roots locals thenBranch
        val _ =
          if thenReturned orelse thenHandled then ()
          else emitLocalDrops (locals, pendingDrops)
        val _ =
          if thenReturned then ()
          else
            (case slot of
               NONE => ()
             | SOME destination =>
                 B.store (cx, storageTy resultTy,
                 #text (coerce (thenValue, resultTy)), destination);
             B.br (cx, joinLabel))
        val _ = B.label (cx, elseLabel)
        val (elseValue, elseReturned, elseHandled) =
          lowerTailExprWith pendingDrops safeNames roots locals elseBranch
        val _ =
          if elseReturned orelse elseHandled then ()
          else emitLocalDrops (locals, pendingDrops)
        val _ =
          if elseReturned then ()
          else
            (case slot of
               NONE => ()
             | SOME destination =>
                 B.store (cx, storageTy resultTy,
                 #text (coerce (elseValue, resultTy)), destination);
             B.br (cx, joinLabel))
        val _ = B.label (cx, joinLabel)
      in
        if thenReturned andalso elseReturned then
          ( B.unreachable cx
          ; ({ text = "", ty = Ir.Unit, const = true }, true, true)
          )
        else
          case slot of
            NONE => ({ text = "", ty = Ir.Unit, const = true }, false, true)
          | SOME source =>
              let val reg = B.load (cx, "if", llvmTy resultTy, source) in
                ({ text = reg, ty = resultTy, const = false }, false, true)
              end
      end
  | Ir.Match (scrutinee, branches, resultTy) =>
      let
        val branchPatternNames =
          List.concat
            (List.map
               (fn (pattern, _, _, _) => patternNames pattern)
               branches)
      in
        if shadowsDrops (branchPatternNames, pendingDrops) then
          (lowerExpr locals expression, false, false)
        else
          let
            val scrutineeValue = lowerExpr locals scrutinee
            val scrutineeBorrowed =
              case #ty scrutineeValue of
                Ir.TBorrow _ => true
              | _ => false
            val scrutineeOwned =
              if scrutineeBorrowed then false
              else
                case scrutinee of
                  Ir.Copy _ => true
                | Ir.Ctor _ => true
                | _ => false
            val scrutineeSafe = safeTailArgument roots safeNames scrutinee
            val scrutineeRoot =
              scrutineeBorrowed andalso rootScrutinee roots scrutinee
            val joinLabel = freshLabel "match.tail.end"
            val slot =
              if isUnit resultTy then NONE else SOME (allocStack resultTy)
            fun emitCleanup cleanup =
              List.app
                (fn CleanupDrop value => dropValue (value, #ty value)
                  | CleanupFree value => freeIfHeap value)
                cleanup
            fun lowerBranches remaining =
              case remaining of
                [] => (B.unreachable cx; true)
              | (pattern, guard, body, drops) :: rest =>
                  let
                    val bodyLabel = freshLabel "match.tail.body"
                    val failure = freshLabel "match.tail.fail"
                    val (locals', cleanup, guardCleanup) =
                      testPattern
                        ( scrutineeOwned, scrutineeBorrowed, scrutineeValue,
                          pattern, bodyLabel, failure, locals )
                    val _ = B.label (cx, bodyLabel)
                    val (cleanup, body, restoreTokens) =
                      case body of
                        Ir.Reset (key, inner) =>
                          let
                            val saved = !(#reuseTokens cx)
                            val _ =
                              #reuseTokens cx :=
                                (key, scrutineeValue) :: saved
                            val cleanup' =
                              List.filter
                                (fn CleanupFree value =>
                                    #text value <> #text scrutineeValue
                                  | _ => true)
                                cleanup
                          in
                            ( cleanup', inner
                            , fn () => #reuseTokens cx := saved )
                          end
                      | _ => (cleanup, body, fn () => ())
                    val _ =
                      case guard of
                        NONE => emitCleanup cleanup
                      | SOME condition =>
                          let
                            val guardPass = freshLabel "match.tail.guardpass"
                            val guardFail = freshLabel "match.tail.guardfail"
                            val conditionValue =
                              coerce (lowerExpr locals' condition, Ir.Bool)
                            val _ =
                              B.condBr (cx, #text conditionValue, guardPass, guardFail)
                            val _ = B.label (cx, guardFail)
                            val _ = emitCleanup guardCleanup
                            val _ = B.br (cx, failure)
                            val _ = B.label (cx, guardPass)
                            val _ = emitCleanup cleanup
                          in
                            ()
                          end
                    val branchNames =
                      if scrutineeSafe then patternNames pattern @ safeNames
                      else safeNames
                    val unshadowed =
                      withoutNames (patternNames pattern, roots)
                    val branchRoots =
                      if scrutineeRoot then
                        boxedPatternNames pattern @ unshadowed
                      else unshadowed
                    val pending = drops @ pendingDrops
                    val (bodyValue, returned, handled) =
                      lowerTailExprWith
                        pending branchNames branchRoots locals' body
                    val _ = restoreTokens ()
                    val _ =
                      if returned orelse handled then ()
                      else emitLocalDrops (locals', pending)
                    val _ =
                      if returned then ()
                      else
                        (case slot of
                           NONE => ()
                         | SOME destination =>
                             B.store (cx, storageTy resultTy,
                 #text (coerce (bodyValue, resultTy)), destination);
             B.br (cx, joinLabel))
                    val restReturned =
                      case rest of
                        [] =>
                          ( B.label (cx, failure)
                          ; B.unreachable cx
                          ; true
                          )
                      | _ =>
                          ( B.label (cx, failure)
                          ; lowerBranches rest
                          )
                  in
                    returned andalso restReturned
                  end
            val allReturned = lowerBranches branches
            val _ =
              if allReturned then ()
              else B.label (cx, joinLabel)
          in
            if allReturned then
              ({ text = "", ty = Ir.Unit, const = true }, true, true)
            else
              case slot of
                NONE =>
                  ({ text = "", ty = Ir.Unit, const = true }, false, true)
              | SOME source =>
                  let val reg = B.load (cx, "match.tail", llvmTy resultTy, source) in
                    ({ text = reg, ty = resultTy, const = false }, false, true)
                  end
          end
      end
  | _ => (lowerExpr locals expression, false, false)

fun lowerTailExpr functionDrops safeNames locals expression =
  let
    val roots =
      List.filter
        (fn name =>
          case findLocal locals name of
            SOME { ty = Ir.TBorrow (_, false), ... } => true
          | _ => false)
        safeNames
  in
    lowerTailExprWith functionDrops safeNames roots locals expression
  end

  in lowerTailExpr end
end
