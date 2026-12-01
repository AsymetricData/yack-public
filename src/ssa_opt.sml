structure SsaOpt =
struct
  fun isConcat (Ir.Bin ("^", _, _, _, _)) = true
    | isConcat _ = false

  fun isVarNamed name (Ir.Var (n, _, _)) = n = name
    | isVarNamed _ _ = false

  fun isLocalName bound n = List.exists (fn x => x = n) bound

  fun borrowSource expression =
    case expression of
      Ir.Var (_, Ir.TBorrow (Ir.TString, _), _) => SOME expression
    | Ir.Borrow (false, Ir.Var (_, ty, _), Ir.TBorrow (Ir.TString, _)) =>
        (case ty of
           Ir.TString => SOME expression
         | Ir.TBorrow (Ir.TString, _) => SOME expression
         | _ => NONE)
    | _ => NONE

  fun copyOfBorrow expression =
    case expression of
      Ir.StringBuiltin ("string_copy", [(value, _)], Ir.TString, _) =>
        borrowSource value
    | _ => NONE

  fun ownedBorrowedVar expression =
    case expression of
      Ir.Borrow (false, Ir.Var (name, Ir.TString, _), Ir.TBorrow (Ir.TString, _)) =>
        SOME name
    | _ => NONE

  fun elideCopyOperand expression =
    case copyOfBorrow expression of
      SOME source => source
    | NONE => expression

  fun flattenConcat expression =
    case expression of
      Ir.Bin ("^", left, right, _, _) =>
        flattenConcat left @ flattenConcat right
    | _ => [expression]

  fun patternBinds name pattern =
    case pattern of
      Ir.PVar (n, _) => n = name
    | Ir.PString (_, SOME rest, _) => patternBinds name rest
    | Ir.PBytes (_, SOME rest, _) => patternBinds name rest
    | Ir.PTuple (ps, _) => List.exists (patternBinds name) ps
    | Ir.PRecord (fields, _) => List.exists (fn (_, p) => patternBinds name p) fields
    | Ir.PCtor (_, _, SOME p, _) => patternBinds name p
    | _ => false

  fun uses name expression =
    let
      val count = ref 0
      fun walk e =
        case e of
          Ir.Var (n, _, _) => if n = name then count := !count + 1 else ()
        | Ir.Bin (_, l, r, _, _) => (walk l; walk r)
        | Ir.Neg (x, _) => walk x
        | Ir.Call (_, xs, _, _) => List.app walk xs
        | Ir.If (c, t, f, _) => (walk c; walk t; walk f)
        | Ir.Let (bindings, body, drops) =>
            let

              fun go [] =
                    ( walk body
                    ; List.app (fn {name = n, ...} => if n = name then count := !count + 1 else ()) drops )
                | go ((n, _, v) :: rest) = (walk v; if n = name then () else go rest)
            in
              go bindings
            end
        | Ir.Tuple (xs, _) => List.app walk xs
        | Ir.Record (fields, _) => List.app (fn (_, x) => walk x) fields
        | Ir.Field (x, _, _) => walk x
        | Ir.RawField (x, _, _) => walk x
        | Ir.TupleIndex (x, _, _) => walk x
        | Ir.Ctor (_, _, x, _, _) => Option.app walk x
        | Ir.Match (s, branches, _) =>
            ( walk s
            ; List.app
                (fn (p, g, body, drops) =>
                  if patternBinds name p then ()
                  else
                    ( Option.app walk g
                    ; walk body
                    ; List.app (fn {name = n, ...} => if n = name then count := !count + 1 else ()) drops ))
                branches )
        | Ir.PrintString (x, _) => walk x
        | Ir.StringBuiltin (_, xs, _, _) => List.app (fn (x, _) => walk x) xs
        | Ir.BytesBuiltin (_, xs, _, _) => List.app (fn (x, _) => walk x) xs
        | Ir.MapBuiltin (_, xs, _, _) => List.app (fn (x, _) => walk x) xs
        | Ir.SysBuiltin (_, xs, _) => List.app walk xs
        | Ir.ArrayBuiltin (_, xs, _, _) => List.app walk xs
        | Ir.Copy (x, _) => walk x
        | Ir.Borrow (_, x, _) => walk x
        | Ir.Apply (f, xs, _) => (walk f; List.app walk xs)
        | _ => ()
    in
      walk expression;
      !count
    end

  fun elideConcatOperands bound (ty, site) operands =
    let
      val indexed =
        List.tabulate (List.length operands, fn i => (i, List.nth (operands, i)))
      fun safeOperand (index, operand) =
        case copyOfBorrow operand of
          SOME source =>
            (case source of
               Ir.Var (n, _, _) => not (isLocalName bound n)
             | _ =>
                 (case ownedBorrowedVar source of
                    SOME name =>
                      not (List.exists
                             (fn (other, expression) =>
                               other <> index andalso uses name expression > 0)
                             indexed)
                  | NONE => false))
        | NONE => true
      fun elide (index, operand) =
        if safeOperand (index, operand) then elideCopyOperand operand else operand
      fun rebuild (first :: rest) =
            List.foldl
              (fn (operand, left) => Ir.Bin ("^", left, operand, ty, site))
              first rest
        | rebuild [] = Ir.StringLit ("", ty)
    in
      rebuild (List.map elide indexed)
    end

  fun replaceHead (name, replacement) expression =
    case expression of
      Ir.Bin ("^", left, right, ty, site) =>
        (case left of
           Ir.Var (n, _, _) =>
             if n = name then SOME (Ir.Bin ("^", replacement, right, ty, site))
             else NONE
         | _ =>
             Option.map (fn left' => Ir.Bin ("^", left', right, ty, site))
               (replaceHead (name, replacement) left))
    | _ => NONE

  fun replaceConcatOperand (name, replacement) expression =
    case expression of
      Ir.Bin ("^", left, right, ty, site) =>
        if isVarNamed name left then
          SOME (Ir.Bin ("^", replacement, right, ty, site))
        else if isVarNamed name right then
          SOME (Ir.Bin ("^", left, replacement, ty, site))
        else
          (case replaceConcatOperand (name, replacement) left of
             SOME left' => SOME (Ir.Bin ("^", left', right, ty, site))
           | NONE =>
               Option.map
                 (fn right' => Ir.Bin ("^", left, right', ty, site))
                 (replaceConcatOperand (name, replacement) right))
    | _ => NONE

  fun fuseInto (name, value) body =
    case body of
      Ir.Bin ("^", _, _, _, _) => replaceHead (name, value) body
    | Ir.Let ((n, ty, first) :: rest, inner, drops) =>
        Option.map (fn first' => Ir.Let ((n, ty, first') :: rest, inner, drops))
          (replaceHead (name, value) first)
    | _ => NONE

  fun patternNames pattern =
    case pattern of
      Ir.PVar (n, _) => [n]
    | Ir.PString (_, SOME rest, _) => patternNames rest
    | Ir.PBytes (_, SOME rest, _) => patternNames rest
    | Ir.PTuple (ps, _) => List.concat (List.map patternNames ps)
    | Ir.PRecord (fields, _) => List.concat (List.map (patternNames o #2) fields)
    | Ir.PCtor (_, _, SOME p, _) => patternNames p
    | _ => []

  fun boundNames expression =
    let
      val names = ref []
      fun add n =
        if List.exists (fn x => x = n) (!names) then () else names := n :: !names
      fun addPattern p = List.app add (patternNames p)
      fun walk e =
        case e of
          Ir.Let (bindings, body, _) =>
            ( List.app (fn (n, _, v) => (walk v; add n)) bindings
            ; walk body )
        | Ir.Bin (_, l, r, _, _) => (walk l; walk r)
        | Ir.Neg (x, _) => walk x
        | Ir.Call (_, xs, _, _) => List.app walk xs
        | Ir.If (c, t, f, _) => (walk c; walk t; walk f)
        | Ir.Tuple (xs, _) => List.app walk xs
        | Ir.Record (fields, _) => List.app (fn (_, x) => walk x) fields
        | Ir.Field (x, _, _) => walk x
        | Ir.RawField (x, _, _) => walk x
        | Ir.TupleIndex (x, _, _) => walk x
        | Ir.Ctor (_, _, x, _, _) => Option.app walk x
        | Ir.Match (s, branches, _) =>
            ( walk s
            ; List.app
                (fn (p, g, body, _) =>
                  (addPattern p; Option.app walk g; walk body))
                branches )
        | Ir.PrintString (x, _) => walk x
        | Ir.StringBuiltin (_, xs, _, _) => List.app (fn (x, _) => walk x) xs
        | Ir.BytesBuiltin (_, xs, _, _) => List.app (fn (x, _) => walk x) xs
        | Ir.MapBuiltin (_, xs, _, _) => List.app (fn (x, _) => walk x) xs
        | Ir.SysBuiltin (_, xs, _) => List.app walk xs
        | Ir.ArrayBuiltin (_, xs, _, _) => List.app walk xs
        | Ir.Copy (x, _) => walk x
        | Ir.Borrow (_, x, _) => walk x
        | Ir.Apply (f, xs, _) => (walk f; List.app walk xs)
        | _ => ()
    in
      walk expression;
      !names
    end

  val fused = ref 0

  datatype useContext =
      UseBuiltin of string
    | UseCall of string
    | UseOther

  val slicingFunctions = ref (fn (_ : string) => false)

  fun allowedContext context =
    case context of
      UseBuiltin name =>
        name <> "string_slice" andalso name <> "string_slice_view"
    | UseCall name => not (!slicingFunctions name)
    | UseOther => false

  fun everyUseBorrowed name expression =
    let
      val ok = ref true
      fun bad () = ok := false
      fun walk context e =
        case e of
          Ir.Var (n, _, _) => if n = name then bad () else ()
        | Ir.Borrow (false, Ir.Var (n, _, _), _) =>
            if n = name then
              (if allowedContext context then () else bad ())
            else ()
        | Ir.Bin (_, l, r, _, _) => (walk UseOther l; walk UseOther r)
        | Ir.Neg (x, _) => walk UseOther x
        | Ir.Call (f, xs, _, _) => List.app (walk (UseCall f)) xs
        | Ir.If (c, t, f, _) =>
            (walk UseOther c; walk context t; walk context f)
        | Ir.Let (bindings, body, drops) =>
            ( List.app
                (fn (n, _, v) =>
                  ( walk UseOther v
                  ; if n = name then bad () else () ))
                bindings
            ; walk context body
            ; List.app
                (fn {name = n, ...} => if n = name then bad () else ())
                drops )
        | Ir.Tuple (xs, _) => List.app (walk UseOther) xs
        | Ir.Record (fields, _) =>
            List.app (fn (_, x) => walk UseOther x) fields
        | Ir.Field (x, _, _) => walk UseOther x
        | Ir.RawField (x, _, _) => walk UseOther x
        | Ir.TupleIndex (x, _, _) => walk UseOther x
        | Ir.Ctor (_, _, x, _, _) => Option.app (walk UseOther) x
        | Ir.Match (s, branches, _) =>
            ( walk UseOther s
            ; List.app
                (fn (p, g, body, drops) =>
                  ( if List.exists (fn n => n = name) (patternNames p) then
                      bad ()
                    else ()
                  ; Option.app (walk UseOther) g
                  ; walk context body
                  ; List.app
                      (fn {name = n, ...} =>
                        if n = name then bad () else ())
                      drops ))
                branches )
        | Ir.PrintString (x, _) => walk UseOther x
        | Ir.StringBuiltin (b, xs, _, _) =>
            List.app (fn (x, _) => walk (UseBuiltin b) x) xs
        | Ir.BytesBuiltin (_, xs, _, _) =>
            List.app (fn (x, _) => walk UseOther x) xs
        | Ir.MapBuiltin (_, xs, _, _) =>
            List.app (fn (x, _) => walk UseOther x) xs
        | Ir.SysBuiltin (_, xs, _) => List.app (walk UseOther) xs
        | Ir.ArrayBuiltin (_, xs, _, _) => List.app (walk UseOther) xs
        | Ir.Copy (x, _) => walk UseOther x
        | Ir.Borrow (_, x, _) => walk UseOther x
        | Ir.Apply (f, xs, _) =>
            (walk UseOther f; List.app (walk UseOther) xs)
        | _ => ()
    in
      walk UseOther expression;
      !ok
    end

  fun sliceSource bound expression =
    case expression of
      Ir.Var (n, Ir.TBorrow (Ir.TString, _), _) =>
        if isLocalName bound n then NONE else SOME (NONE, expression)
    | Ir.Borrow (false, Ir.Var (n, Ir.TString, _), Ir.TBorrow (Ir.TString, _)) =>
        SOME (SOME n, expression)
    | _ => NONE

  fun sliceOf bound expression =
    case expression of
      Ir.StringBuiltin
          ("string_slice", (value, false) :: indices, Ir.TString, site) =>
        (case (sliceSource bound value, indices) of
           (SOME source, [(start, startConsume), (stop, stopConsume)]) =>
             SOME (source, start, startConsume, stop, stopConsume, site)
         | _ => NONE)
    | _ => NONE

  val sliced = ref 0

  fun viewBinding (name, source, start, startConsume, stop, stopConsume, site)
    body drops =
    let
      val value =
        Ir.StringBuiltin
          ( "string_slice_view"
          , [ (source, false)
            , (start, startConsume)
            , (stop, stopConsume)
            ]
          , Ir.TBorrow (Ir.TString, false)
          , site )
      val drops =
        List.filter (fn {name = n, ...} => n <> name) drops
    in
      ( sliced := !sliced + 1
      ; Ir.Let ([(name, Ir.TBorrow (Ir.TString, false), value)], body, drops) )
    end

  fun rewrite bound expression =
    case expression of
      Ir.Let ([(name, ty, value)], body, drops) =>
        let
          val value = rewrite bound value
          val body = rewrite bound body
          val dropped = List.exists (fn {name = n, ...} => n = name) drops
          fun keep () =
            if isConcat value andalso not dropped then
              case uses name body of
                1 =>
                  (case fuseInto (name, value) body of
                     SOME body' =>
                       ( fused := !fused + 1
                       ; if null drops then body'
                         else Ir.Let ([], body', drops) )
                   | NONE => Ir.Let ([(name, ty, value)], body, drops))
              | _ => Ir.Let ([(name, ty, value)], body, drops)
            else Ir.Let ([(name, ty, value)], body, drops)
        in

          let
            val concatRewrite =
              case copyOfBorrow value of
                SOME source =>
                  if not dropped andalso uses name body = 1
                     andalso (case source of
                                Ir.Var (n, _, _) => not (isLocalName bound n)
                              | _ =>
                                  (case ownedBorrowedVar source of
                                     SOME n => uses n body = 0
                                   | NONE => false))
                  then
                    (case replaceConcatOperand (name, source) body of
                       SOME body' =>
                         if null drops then body' else Ir.Let ([], body', drops)
                     | NONE => keep ())
                  else keep ()
              | NONE => keep ()

            val viewEligible =
              case sliceOf bound value of
                SOME ((owner, source), start, startConsume, stop, stopConsume,
                      site) =>
                  if dropped andalso ty = Ir.TString
                     andalso everyUseBorrowed name body
                     andalso
                       (case owner of
                          NONE => true
                        | SOME n => uses n body = 0)
                  then
                    SOME (source, start, startConsume, stop, stopConsume, site)
                  else NONE
              | NONE => NONE
          in
            case viewEligible of
              SOME (source, start, startConsume, stop, stopConsume, site) =>
                viewBinding (name, source, start, startConsume, stop,
                             stopConsume, site) body drops
            | NONE => concatRewrite
          end
        end
    | Ir.Let (bindings, body, drops) =>
        Ir.Let (List.map (fn (n, t, v) => (n, t, rewrite bound v)) bindings,
                rewrite bound body, drops)
    | Ir.Bin ("^", _, _, ty, site) =>
        elideConcatOperands bound (ty, site)
          (List.map (rewrite bound) (flattenConcat expression))
    | Ir.Bin (operator, l, r, ty, site) =>
        Ir.Bin (operator, rewrite bound l, rewrite bound r, ty, site)
    | Ir.Neg (x, ty) => Ir.Neg (rewrite bound x, ty)
    | Ir.Call (f, xs, ty, escaping) => Ir.Call (f, List.map (rewrite bound) xs, ty, escaping)
    | Ir.If (c, t, f, ty) => Ir.If (rewrite bound c, rewrite bound t, rewrite bound f, ty)
    | Ir.Tuple (xs, ty) => Ir.Tuple (List.map (rewrite bound) xs, ty)
    | Ir.Record (fields, ty) =>
        Ir.Record (List.map (fn (n, x) => (n, rewrite bound x)) fields, ty)
    | Ir.Field (x, i, ty) => Ir.Field (rewrite bound x, i, ty)
    | Ir.RawField (x, i, ty) => Ir.RawField (rewrite bound x, i, ty)
    | Ir.TupleIndex (x, i, ty) => Ir.TupleIndex (rewrite bound x, i, ty)
    | Ir.Ctor (d, c, x, ty, site) => Ir.Ctor (d, c, Option.map (rewrite bound) x, ty, site)
    | Ir.Match (s, branches, ty) =>
        Ir.Match (rewrite bound s,
                  List.map (fn (p, g, body, drops) =>
                    (p, Option.map (rewrite bound) g, rewrite bound body, drops)) branches,
                  ty)
    | Ir.PrintString (x, consume) => Ir.PrintString (rewrite bound x, consume)
    | Ir.StringBuiltin (n, xs, ty, site) =>
        Ir.StringBuiltin (n, List.map (fn (x, c) => (rewrite bound x, c)) xs, ty, site)
    | Ir.BytesBuiltin (n, xs, ty, site) =>
        Ir.BytesBuiltin (n, List.map (fn (x, c) => (rewrite bound x, c)) xs, ty, site)
    | Ir.MapBuiltin (n, xs, ty, site) =>
        Ir.MapBuiltin (n, List.map (fn (x, c) => (rewrite bound x, c)) xs, ty, site)
    | Ir.SysBuiltin (n, xs, ty) => Ir.SysBuiltin (n, List.map (rewrite bound) xs, ty)
    | Ir.ArrayBuiltin (n, xs, ty, site) =>
        Ir.ArrayBuiltin (n, List.map (rewrite bound) xs, ty, site)
    | Ir.Copy (x, ty) => Ir.Copy (rewrite bound x, ty)
    | Ir.Borrow (m, x, ty) => Ir.Borrow (m, rewrite bound x, ty)
    | Ir.Apply (f, xs, ty) => Ir.Apply (rewrite bound f, List.map (rewrite bound) xs, ty)
    | other => other

  fun sliceScan expression =
    let
      val direct = ref false
      val callees = ref ([] : string list)
      fun walk e =
        case e of
          Ir.StringBuiltin ("string_slice", _, _, _) => direct := true
        | Ir.StringBuiltin ("string_slice_view", _, _, _) => direct := true
        | Ir.Bin (_, l, r, _, _) => (walk l; walk r)
        | Ir.Neg (x, _) => walk x
        | Ir.Call (n, xs, _, _) =>
            (callees := n :: !callees; List.app walk xs)
        | Ir.Apply (f, xs, _) => (direct := true; walk f; List.app walk xs)
        | Ir.If (c, t, f, _) => (walk c; walk t; walk f)
        | Ir.Let (bindings, body, _) =>
            ( List.app (fn (_, _, v) => walk v) bindings
            ; walk body )
        | Ir.Tuple (xs, _) => List.app walk xs
        | Ir.Record (fields, _) => List.app (fn (_, x) => walk x) fields
        | Ir.Field (x, _, _) => walk x
        | Ir.RawField (x, _, _) => walk x
        | Ir.TupleIndex (x, _, _) => walk x
        | Ir.Ctor (_, _, x, _, _) => Option.app walk x
        | Ir.Match (s, branches, _) =>
            ( walk s
            ; List.app
                (fn (_, guard, body, _) =>
                  (Option.app walk guard; walk body))
                branches )
        | Ir.PrintString (x, _) => walk x
        | Ir.StringBuiltin (_, xs, _, _) =>
            List.app (fn (x, _) => walk x) xs
        | Ir.BytesBuiltin (_, xs, _, _) =>
            List.app (fn (x, _) => walk x) xs
        | Ir.MapBuiltin (_, xs, _, _) =>
            List.app (fn (x, _) => walk x) xs
        | Ir.SysBuiltin (_, xs, _) => List.app walk xs
        | Ir.ArrayBuiltin (_, xs, _, _) => List.app walk xs
        | Ir.Copy (x, _) => walk x
        | Ir.Borrow (_, x, _) => walk x
        | _ => ()
    in
      walk expression;
      (!direct, !callees)
    end

  fun slicingSet (functions : Ir.funDef list) =
    let
      val scanned =
        List.map
          (fn (f : Ir.funDef) => (#name f, sliceScan (#body f)))
          functions
      val table = ref (List.map (fn (n, (direct, _)) => (n, direct)) scanned)
      fun isSlicing name =
        case List.find (fn (n, _) => n = name) (!table) of
          SOME (_, flag) => flag
        | NONE => false
      fun round () =
        let
          val next =
            List.map
              (fn (n, (direct, callees)) =>
                (n, direct orelse List.exists isSlicing callees))
              scanned
          val changed = next <> !table
        in
          table := next;
          if changed then round () else ()
        end
    in
      round ();
      isSlicing
    end

  fun optimize (program : Ir.program) : Ir.program =
    let
      val _ = slicingFunctions := slicingSet (#functions program)
    in
      { datatypes = #datatypes program
      , externs = #externs program
      , functions =
          List.map
            (fn (f : Ir.funDef) =>
              { sourceName = #sourceName f
              , name = #name f
              , params = #params f
              , result = #result f
              , recursive = #recursive f
              , body = rewrite (boundNames (#body f)) (#body f)
              , drops = #drops f
              , borrowed = #borrowed f
              })
            (#functions program)
      }
    end
end
