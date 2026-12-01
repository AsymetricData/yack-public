structure ReuseShape =
struct
  fun visit (atNode : Ir.expr -> bool, expr : Ir.expr) : bool =
    let
      fun any expressions =
        List.exists (fn expression => visit (atNode, expression)) expressions
      fun one expression = visit (atNode, expression)
      fun fields entries = List.exists (fn (_, value) => one value) entries
      fun pairs arguments = List.exists (fn (value, _) => one value) arguments
    in
      atNode expr orelse
      (case expr of
         Ir.Let (bindings, body, _) =>
           one body orelse
           List.exists (fn (_, _, value) => one value) bindings
       | Ir.Call (_, arguments, _, _) => any arguments
       | Ir.MakeClosure {captures, ...} => any captures
       | Ir.Apply (callee, arguments, _) => one callee orelse any arguments
       | Ir.Tuple (elements, _) => any elements
       | Ir.Record (entries, _) => fields entries
       | Ir.Field (record, _, _) => one record
       | Ir.TupleIndex (value, _, _) => one value
       | Ir.RawField (value, _, _) => one value
       | Ir.Copy (value, _) => one value
       | Ir.Borrow (_, value, _) => one value
       | Ir.Neg (value, _) => one value
       | Ir.Bin (_, left, right, _, _) => one left orelse one right
       | Ir.Ctor (_, _, SOME argument, _, _) => one argument
       | Ir.If (condition, thenBranch, elseBranch, _) =>
           one condition orelse one thenBranch orelse one elseBranch
       | Ir.Match (scrutinee, branches, _) =>
           one scrutinee orelse
           List.exists (fn (_, _, body, _) => one body) branches
       | Ir.StringBuiltin (_, arguments, _, _) => pairs arguments
       | Ir.BytesBuiltin (_, arguments, _, _) => pairs arguments
       | Ir.MapBuiltin (_, arguments, _, _) => pairs arguments
       | Ir.SysBuiltin (_, arguments, _) => any arguments
       | Ir.ArrayBuiltin (_, arguments, _, _) => any arguments
       | Ir.PrintString (value, _) => one value
       | Ir.Reset (_, _) => false
       | Ir.Release (_, _) => false
       | Ir.IntLit _ => false
       | Ir.FloatLit _ => false
       | Ir.StringLit _ => false
       | Ir.BoolLit _ => false
       | Ir.UnitLit => false
       | Ir.Var _ => false
       | Ir.Ctor (_, _, NONE, _, _) => false
       | Ir.Closure _ => false
       | Ir.ClosureRef _ => false)
    end

  fun rebuilds (compatible : string -> bool, expr : Ir.expr) =
    visit
      ( (fn node =>
            case node of
              Ir.Ctor (found, _, SOME _, _, _) => compatible found
            | _ => false)
      , expr )

  fun caseOnParam (param : string, node : Ir.expr) =
    case node of
      Ir.Match (scrutinee, branches, _) =>
        (case scrutinee of
           Ir.Var (name, Ir.TData (dataName, _, _), _) =>
             name = param andalso
             List.exists
               (fn (_, _, body, _) => rebuilds (fn found => found = dataName,
                                                body))
               branches
         | _ => false)
    | _ => false

  fun paramRebuilds (param : string, body : Ir.expr) =
    visit (fn node => caseOnParam (param, node), body)
end
