structure Reuse :
sig
  val enabled : bool ref
  val setEnabled : bool -> unit
  val requested : unit -> bool

  val annotate : Ir.program -> Ir.program

  val validate : Ir.program -> string list
end =
struct
  val enabled = ref true
  fun setEnabled value = enabled := value
  fun requested () =
    !enabled andalso not (OS.Process.getEnv "YACK_NO_REUSE" = SOME "1")

  fun reuseCandidate ((key, from), compatible, expr) =
    case expr of
      Ir.Ctor (found, constructor, SOME argument, ty, siteRef) =>
        if compatible found
           andalso not (InlineData.isInline found)
           andalso (case Ir.baseSite (!siteRef) of
                      Ir.NativeStack => false
                    | _ => true)
        then
          SOME (Ir.Ctor
                  ( found, constructor, SOME argument, ty
                  , ref (Ir.ReuseOf (key, from, !siteRef)) ))
        else NONE
    | _ => NONE

  fun annotateSpine (token, compatible, expr) =
    let
      val key = #1 token
      fun list (arguments, rebuild) =
        let
          fun go ([], _) = NONE
            | go (argument :: rest, acc) =
                (case annotateSpine (token, compatible, argument) of
                   NONE => go (rest, argument :: acc)
                 | SOME argument' =>
                     SOME (rebuild (List.revAppend (acc, argument' :: rest))))
        in
          go (arguments, [])
        end
      fun pairs (arguments, rebuild) =
        let
          fun go ([], _) = NONE
            | go ((argument, flag) :: rest, acc) =
                (case annotateSpine (token, compatible, argument) of
                   NONE => go (rest, (argument, flag) :: acc)
                 | SOME argument' =>
                     SOME (rebuild
                             (List.revAppend (acc, (argument', flag) :: rest))))
        in
          go (arguments, [])
        end
      fun fields (entries, rebuild) =
        let
          fun go ([], _) = NONE
            | go ((name, value) :: rest, acc) =
                (case annotateSpine (token, compatible, value) of
                   NONE => go (rest, (name, value) :: acc)
                 | SOME value' =>
                     SOME (rebuild
                             (List.revAppend (acc, (name, value') :: rest))))
        in
          go (entries, [])
        end
      fun one (value, rebuild) =
        case annotateSpine (token, compatible, value) of
          SOME value' => SOME (rebuild value')
        | NONE => NONE
      fun two (left, right, rebuild) =
        case annotateSpine (token, compatible, left) of
          SOME left' => SOME (rebuild (left', right))
        | NONE =>
            (case annotateSpine (token, compatible, right) of
               SOME right' => SOME (rebuild (left, right'))
             | NONE => NONE)

      fun matchBranches (scrutinee, branches, ty) =
        let
          fun wrap (pattern, guard, body, drops) =
            (pattern, guard, Ir.Release (key, body), drops)
          fun go ([], _) = NONE
            | go ((branch as (pattern, guard, body, drops)) :: rest, acc) =
                (case annotateSpine (token, compatible, body) of
                   NONE => go (rest, branch :: acc)
                 | SOME body' =>
                     let
                       val earlier = List.map wrap (List.rev acc)
                       val after = List.map wrap rest
                     in
                       SOME (Ir.Match
                               ( scrutinee
                               , List.revAppend
                                   (earlier, (pattern, guard, body', drops) ::
                                            after)
                               , ty ))
                     end)
        in
          go (branches, [])
        end
    in
      case reuseCandidate (token, compatible, expr) of
        SOME rebuilt => SOME rebuilt
      | NONE =>
          case expr of
            Ir.MakeClosure _ => NONE
          | Ir.Let (bindings, body, drops) =>
              let
                fun bindingsOnly ([], _) = NONE
                  | bindingsOnly ((n, t, value) :: rest, acc) =
                      (case annotateSpine (token, compatible, value) of
                         NONE => bindingsOnly (rest, (n, t, value) :: acc)
                       | SOME value' =>
                           SOME (Ir.Let
                                   ( List.revAppend
                                       (acc, (n, t, value') :: rest)
                                   , body, drops )))
              in
                (case annotateSpine (token, compatible, body) of
                   SOME body' => SOME (Ir.Let (bindings, body', drops))
                 | NONE => bindingsOnly (bindings, []))
              end
          | Ir.Call (name, arguments, ty, escaping) =>
              list (arguments, fn arguments' =>
                      Ir.Call (name, arguments', ty, escaping))
          | Ir.Apply (callee, arguments, ty) =>
              (case annotateSpine (token, compatible, callee) of
                 SOME callee' => SOME (Ir.Apply (callee', arguments, ty))
               | NONE =>
                   list (arguments, fn arguments' =>
                           Ir.Apply (callee, arguments', ty)))
          | Ir.Tuple (elements, ty) =>
              list (elements, fn elements' => Ir.Tuple (elements', ty))
          | Ir.Record (entries, ty) =>
              fields (entries, fn entries' => Ir.Record (entries', ty))
          | Ir.Field (record, index, ty) =>
              one (record, fn record' => Ir.Field (record', index, ty))
          | Ir.TupleIndex (value, index, ty) =>
              one (value, fn value' => Ir.TupleIndex (value', index, ty))
          | Ir.RawField (value, offset, ty) =>
              one (value, fn value' => Ir.RawField (value', offset, ty))
          | Ir.Copy (value, ty) =>
              one (value, fn value' => Ir.Copy (value', ty))
          | Ir.Borrow (shared, value, ty) =>
              one (value, fn value' => Ir.Borrow (shared, value', ty))
          | Ir.Neg (value, ty) =>
              one (value, fn value' => Ir.Neg (value', ty))
          | Ir.Bin (operator, left, right, ty, siteRef) =>
              two (left, right, fn (left', right') =>
                     Ir.Bin (operator, left', right', ty, siteRef))
          | Ir.Ctor (dataName, constructor, SOME argument, ty, siteRef) =>
              one (argument, fn argument' =>
                     Ir.Ctor (dataName, constructor, SOME argument', ty, siteRef))
          | Ir.If (condition, thenBranch, elseBranch, ty) =>
              (case annotateSpine (token, compatible, condition) of
                 SOME condition' =>
                   SOME (Ir.If (condition', thenBranch, elseBranch, ty))
               | NONE =>
                   let
                     val thenResult =
                       annotateSpine (token, compatible, thenBranch)
                     val elseResult =
                       annotateSpine (token, compatible, elseBranch)
                   in
                     case (thenResult, elseResult) of
                       (NONE, NONE) => NONE
                     | (SOME thenBranch', SOME elseBranch') =>
                         SOME (Ir.If (condition, thenBranch', elseBranch', ty))
                     | (SOME thenBranch', NONE) =>
                         SOME (Ir.If
                                 ( condition, thenBranch'
                                 , Ir.Release (key, elseBranch), ty ))
                     | (NONE, SOME elseBranch') =>
                         SOME (Ir.If
                                 ( condition
                                 , Ir.Release (key, thenBranch)
                                 , elseBranch', ty ))
                   end)
          | Ir.Match (scrutinee, branches, ty) =>
              (case annotateSpine (token, compatible, scrutinee) of
                 SOME scrutinee' =>
                   SOME (Ir.Match (scrutinee', branches, ty))
               | NONE => matchBranches (scrutinee, branches, ty))
          | Ir.StringBuiltin (name, arguments, ty, siteRef) =>
              pairs (arguments, fn arguments' =>
                       Ir.StringBuiltin (name, arguments', ty, siteRef))
          | Ir.BytesBuiltin (name, arguments, ty, siteRef) =>
              pairs (arguments, fn arguments' =>
                       Ir.BytesBuiltin (name, arguments', ty, siteRef))
          | Ir.MapBuiltin (name, arguments, ty, siteRef) =>
              pairs (arguments, fn arguments' =>
                       Ir.MapBuiltin (name, arguments', ty, siteRef))
          | Ir.SysBuiltin (name, arguments, ty) =>
              list (arguments, fn arguments' =>
                      Ir.SysBuiltin (name, arguments', ty))
          | Ir.ArrayBuiltin (name, arguments, ty, siteRef) =>
              list (arguments, fn arguments' =>
                      Ir.ArrayBuiltin (name, arguments', ty, siteRef))
          | Ir.PrintString (value, newline) =>
              one (value, fn value' => Ir.PrintString (value', newline))

          | Ir.Reset (_, _) => NONE
          | Ir.Release (_, _) => NONE
          | Ir.IntLit _ => NONE
          | Ir.FloatLit _ => NONE
          | Ir.StringLit _ => NONE
          | Ir.BoolLit _ => NONE
          | Ir.UnitLit => NONE
          | Ir.Var _ => NONE
          | Ir.Ctor (_, _, NONE, _, _) => NONE
          | Ir.Closure _ => NONE
          | Ir.ClosureRef _ => NONE
    end

  fun annotateExpr (counter, sameLayout, sameShape, expr) =
    let
      fun sub expression =
        annotateExpr (counter, sameLayout, sameShape, expression)
      fun subList expressions = List.map sub expressions
      fun annotatedBranch (scrutinee, (pattern, guard, body, drops)) =
        let
          val body = sub body
          val dataName =
            case (scrutinee, pattern, guard) of
              ( Ir.Var (_, Ir.TData (dataType, _, _), _)
              , Ir.PCtor (patternType, _, SOME _, _)
              , NONE ) =>
                  if dataType = patternType then SOME patternType else NONE
            | _ => NONE
        in
          case dataName of
            NONE => (pattern, guard, body, drops)
          | SOME dataName =>
              let
                val key = "reuse#" ^ Int.toString (!counter)
                val token = (key, dataName)

                fun sameLayoutOf found = sameLayout (dataName, found)
                fun sameShapeOf found = sameShape (dataName, found)
                val mayRebuild =
                  ReuseShape.rebuilds
                    (fn found => sameLayoutOf found orelse sameShapeOf found,
                     body)
                val chosen =
                  if not mayRebuild then NONE
                  else
                    case annotateSpine (token, sameLayoutOf, body) of
                      SOME body' => SOME body'
                    | NONE => annotateSpine (token, sameShapeOf, body)
              in
                case chosen of
                  NONE => (pattern, guard, body, drops)
                | SOME body' =>
                    ( counter := !counter + 1
                    ; (pattern, guard, Ir.Reset (key, body'), drops) )
              end
        end
    in
      case expr of
        Ir.Match (scrutinee, branches, ty) =>
          let val scrutinee = sub scrutinee
          in
            Ir.Match
              ( scrutinee
              , List.map (fn branch => annotatedBranch (scrutinee, branch)) branches
              , ty )
          end
      | Ir.MakeClosure {lam, captures, ty} =>
          Ir.MakeClosure
            { lam = lam, captures = subList captures, ty = ty }
      | Ir.Let (bindings, body, drops) =>
          Ir.Let
            ( List.map (fn (n, t, v) => (n, t, sub v)) bindings
            , sub body, drops )
      | Ir.If (condition, thenBranch, elseBranch, ty) =>
          Ir.If (sub condition, sub thenBranch, sub elseBranch, ty)
      | Ir.Tuple (elements, ty) => Ir.Tuple (subList elements, ty)
      | Ir.Record (entries, ty) =>
          Ir.Record (List.map (fn (n, v) => (n, sub v)) entries, ty)
      | Ir.Field (record, index, ty) => Ir.Field (sub record, index, ty)
      | Ir.TupleIndex (value, index, ty) =>
          Ir.TupleIndex (sub value, index, ty)
      | Ir.RawField (value, offset, ty) => Ir.RawField (sub value, offset, ty)
      | Ir.Copy (value, ty) => Ir.Copy (sub value, ty)
      | Ir.Borrow (shared, value, ty) => Ir.Borrow (shared, sub value, ty)
      | Ir.Neg (value, ty) => Ir.Neg (sub value, ty)
      | Ir.Bin (operator, left, right, ty, siteRef) =>
          Ir.Bin (operator, sub left, sub right, ty, siteRef)
      | Ir.Call (name, arguments, ty, escaping) =>
          Ir.Call (name, subList arguments, ty, escaping)
      | Ir.Apply (callee, arguments, ty) =>
          Ir.Apply (sub callee, subList arguments, ty)
      | Ir.Ctor (dataName, constructor, argument, ty, siteRef) =>
          Ir.Ctor (dataName, constructor, Option.map sub argument, ty, siteRef)
      | Ir.PrintString (value, newline) =>
          Ir.PrintString (sub value, newline)
      | Ir.StringBuiltin (name, arguments, ty, siteRef) =>
          Ir.StringBuiltin
            (name, List.map (fn (v, f) => (sub v, f)) arguments, ty, siteRef)
      | Ir.BytesBuiltin (name, arguments, ty, siteRef) =>
          Ir.BytesBuiltin
            (name, List.map (fn (v, f) => (sub v, f)) arguments, ty, siteRef)
      | Ir.MapBuiltin (name, arguments, ty, siteRef) =>
          Ir.MapBuiltin
            (name, List.map (fn (v, f) => (sub v, f)) arguments, ty, siteRef)
      | Ir.SysBuiltin (name, arguments, ty) =>
          Ir.SysBuiltin (name, subList arguments, ty)
      | Ir.ArrayBuiltin (name, arguments, ty, siteRef) =>
          Ir.ArrayBuiltin (name, subList arguments, ty, siteRef)
      | Ir.Reset (key, value) => Ir.Reset (key, sub value)
      | Ir.Release (key, value) => Ir.Release (key, sub value)
      | Ir.IntLit _ => expr
      | Ir.FloatLit _ => expr
      | Ir.StringLit _ => expr
      | Ir.BoolLit _ => expr
      | Ir.UnitLit => expr
      | Ir.Var _ => expr
      | Ir.Closure _ => expr
      | Ir.ClosureRef _ => expr
    end

  fun annotate (program : Ir.program) =
    if not (requested ()) then program
    else
      let
        val counter = ref 0
        val definitions = #datatypes program
        fun definitionOf name =
          List.find
            (fn (definition : Ir.dataDef) => #name definition = name)
            definitions
        fun layoutOf name =
          case definitionOf name of
            SOME definition => SOME (LlvmData.layoutText definition)
          | NONE => NONE

        fun sameLayout (left, right) =
          left = right orelse
          (case (layoutOf left, layoutOf right) of
             (SOME a, SOME b) => a = b
           | _ => false)

        fun payloadSlots (definition : Ir.dataDef) =
          List.map
            (fn (_, argument) =>
               case argument of NONE => false | SOME _ => true)
            (#constructors definition)
        fun sameShape (left, right) =
          not (InlineData.isInline left) andalso
          not (InlineData.isInline right) andalso
          (case (definitionOf left, definitionOf right) of
             (SOME a, SOME b) =>
               payloadSlots a = payloadSlots b andalso
               not (List.null (#constructors a))
           | _ => false)
      in
        { datatypes = #datatypes program
        , functions =
            List.map
              (fn (definition : Ir.funDef) =>
                { sourceName = #sourceName definition
                , name = #name definition
                , params = #params definition
                , result = #result definition
                , recursive = #recursive definition
                , body =
                     annotateExpr
                       (counter, sameLayout, sameShape, #body definition)
                , drops = #drops definition
                , borrowed = #borrowed definition
                })
              (#functions program)
        , externs = #externs program
        }
      end

  fun validate (program : Ir.program) =
    let
      fun add ((a, b), (c, d)) = (a + c, b + d)
      fun bounds (key, expr) =
        let
          fun many expressions =
            List.foldl
              (fn (expression, total) => add (total, bounds (key, expression)))
              (0, 0) expressions
          fun entries listing =
            List.foldl
              (fn ((value, _), total) => add (total, bounds (key, value)))
              (0, 0) listing
          fun branchBounds branches =
            case branches of
              [] => (0, 0)
            | (_, guard, body, _) :: rest =>
                let
                  val guardBounds =
                    case guard of
                      SOME condition => bounds (key, condition)
                    | NONE => (0, 0)
                  val here = add (guardBounds, bounds (key, body))
                in
                  case rest of
                    [] => here
                  | _ =>
                      let val (low, high) = branchBounds rest
                      in (Int.min (#1 here, low), Int.max (#2 here, high))
                      end
                end
        in
          case expr of
            Ir.Ctor (_, _, argument, _, siteRef) =>
              let
                val own =
                  case !siteRef of
                    Ir.ReuseOf (found, _, _) =>
                      if found = key then (1, 1) else (0, 0)
                  | _ => (0, 0)
              in
                add
                  ( own
                  , case argument of
                      SOME value => bounds (key, value)
                    | NONE => (0, 0) )
              end
          | Ir.Release (found, body) =>
              add
                ( (if found = key then (1, 1) else (0, 0))
                , bounds (key, body) )
          | Ir.Reset (_, body) => bounds (key, body)
          | Ir.If (condition, thenBranch, elseBranch, _) =>
              let
                val (conditionLow, conditionHigh) = bounds (key, condition)
                val (thenLow, thenHigh) = bounds (key, thenBranch)
                val (elseLow, elseHigh) = bounds (key, elseBranch)
              in
                ( conditionLow + Int.min (thenLow, elseLow)
                , conditionHigh + Int.max (thenHigh, elseHigh) )
              end
          | Ir.Match (scrutinee, branches, _) =>
              add (bounds (key, scrutinee), branchBounds branches)
          | Ir.Let (bindings, body, _) =>
              let
                val bound =
                  List.foldl
                    (fn ((_, _, value), total) =>
                      add (total, bounds (key, value)))
                    (0, 0) bindings
              in
                add (bound, bounds (key, body))
              end
          | Ir.Tuple (elements, _) => many elements
          | Ir.Record (fields, _) =>
              List.foldl
                (fn ((_, value), total) => add (total, bounds (key, value)))
                (0, 0) fields
          | Ir.Field (record, _, _) => bounds (key, record)
          | Ir.TupleIndex (value, _, _) => bounds (key, value)
          | Ir.RawField (value, _, _) => bounds (key, value)
          | Ir.Copy (value, _) => bounds (key, value)
          | Ir.Borrow (_, value, _) => bounds (key, value)
          | Ir.Neg (value, _) => bounds (key, value)
          | Ir.Bin (_, left, right, _, _) =>
              add (bounds (key, left), bounds (key, right))
          | Ir.Call (_, arguments, _, _) => many arguments
          | Ir.Apply (callee, arguments, _) =>
              add (bounds (key, callee), many arguments)
          | Ir.PrintString (value, _) => bounds (key, value)
          | Ir.StringBuiltin (_, arguments, _, _) => entries arguments
          | Ir.BytesBuiltin (_, arguments, _, _) => entries arguments
          | Ir.MapBuiltin (_, arguments, _, _) => entries arguments
          | Ir.SysBuiltin (_, arguments, _) => many arguments
          | Ir.ArrayBuiltin (_, arguments, _, _) => many arguments
          | Ir.IntLit _ => (0, 0)
          | Ir.FloatLit _ => (0, 0)
          | Ir.StringLit _ => (0, 0)
          | Ir.BoolLit _ => (0, 0)
          | Ir.UnitLit => (0, 0)
          | Ir.Var _ => (0, 0)
          | Ir.Closure _ => (0, 0)
          | Ir.ClosureRef _ => (0, 0)
          | Ir.MakeClosure {captures, ...} => many captures
        end
      fun check (expr, findings) =
        let
          fun many expressions =
            List.foldl
              (fn (expression, total) => check (expression, total))
              findings expressions
          fun entries listing =
            List.foldl
              (fn ((value, _), total) => check (value, total))
              findings listing
        in
          case expr of
            Ir.Reset (key, body) =>
              let
                val (low, high) = bounds (key, body)
                val findings =
                  if low = 1 andalso high = 1 then findings
                  else
                    ("reuse validation: token " ^ key ^ " used " ^
                     Int.toString low ^ " to " ^ Int.toString high ^
                     " time(s) on one path") :: findings
              in
                check (body, findings)
              end
          | Ir.Release (_, body) => check (body, findings)
          | Ir.MakeClosure {captures, ...} => many captures
          | Ir.Match (scrutinee, branches, _) =>
              List.foldl
                (fn ((_, guard, body, _), total) =>
                  let
                    val total =
                      case guard of
                        SOME condition => check (condition, total)
                      | NONE => total
                  in
                    check (body, total)
                  end)
                (check (scrutinee, findings)) branches
          | Ir.Let (bindings, body, _) =>
              check (body,
                List.foldl
                  (fn ((_, _, value), total) => check (value, total))
                  findings bindings)
          | Ir.If (condition, thenBranch, elseBranch, _) =>
              check (elseBranch,
                check (thenBranch, check (condition, findings)))
          | Ir.Tuple (elements, _) => many elements
          | Ir.Record (fields, _) =>
              List.foldl
                (fn ((_, value), total) => check (value, total))
                findings fields
          | Ir.Field (record, _, _) => check (record, findings)
          | Ir.TupleIndex (value, _, _) => check (value, findings)
          | Ir.RawField (value, _, _) => check (value, findings)
          | Ir.Copy (value, _) => check (value, findings)
          | Ir.Borrow (_, value, _) => check (value, findings)
          | Ir.Neg (value, _) => check (value, findings)
          | Ir.Bin (_, left, right, _, _) =>
              check (right, check (left, findings))
          | Ir.Call (_, arguments, _, _) => many arguments
          | Ir.Apply (callee, arguments, _) => check (callee, many arguments)
          | Ir.Ctor (_, _, SOME argument, _, _) => check (argument, findings)
          | Ir.PrintString (value, _) => check (value, findings)
          | Ir.StringBuiltin (_, arguments, _, _) => entries arguments
          | Ir.BytesBuiltin (_, arguments, _, _) => entries arguments
          | Ir.MapBuiltin (_, arguments, _, _) => entries arguments
          | Ir.SysBuiltin (_, arguments, _) => many arguments
          | Ir.ArrayBuiltin (_, arguments, _, _) => many arguments
          | Ir.IntLit _ => findings
          | Ir.FloatLit _ => findings
          | Ir.StringLit _ => findings
          | Ir.BoolLit _ => findings
          | Ir.UnitLit => findings
          | Ir.Var _ => findings
          | Ir.Ctor (_, _, NONE, _, _) => findings
          | Ir.Closure _ => findings
          | Ir.ClosureRef _ => findings
        end
    in
      List.foldl
        (fn (definition : Ir.funDef, findings) =>
          findings @
          List.map
            (fn finding => #sourceName definition ^ ": " ^ finding)
            (check (#body definition, [])))
        [] (#functions program)
    end

end
