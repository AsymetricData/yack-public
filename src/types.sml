structure Types =
struct
  datatype property = Copy | Affine | Linear
  datatype varKind = Ordinary | Equality | Numeric | Natural

  datatype ty =
      TVar of int * tv ref
    | TEqVar of int * tv ref
    | TNumVar of int * tv ref

    | TNat of int
    | TNatVar of int * tv ref
    | TNatSum of int * ((int * tv ref) * int) list
    | TInt of int
    | TIntLit of int * Int64.int * tv ref
    | TFloat of int
    | TFloatLit of int * real * tv ref
    | TBool
    | TUnit
    | TToken
    | TResource
    | TString
    | TCPtr

    | TExternPtr of string
    | TArray of ty
    | TMap of ty
    | TCon of
        { name : string
        , property : property
        , fields : (string * ty) list
        }
    | TRecord of (string * ty) list
    | TTuple of ty list
    | TData of data
    | TDataApp of data * ty list
    | TBorrow of ty * bool * int option
    | TConsume of ty
    | TAtMost of ty
    | TFun of ty list * ty

  and tv =
      Unbound
    | Link of ty

  and data =
    Data of
      { name : string
      , params : ty list
      , property : property ref
      , constructors : (string * ty option) list ref
      }

  type context =
    { next : int ref
    , nextLiteral : int ref
    }

  fun newContext () : context =
    { next = ref 0
    , nextLiteral = ref 0
    }

  fun fresh ({next, ...} : context) =
    let
      val id = !next
      val _ = next := id + 1
    in
      TVar (id, ref Unbound)
    end

  fun freshEquality ({next, ...} : context) =
    let
      val id = !next
      val _ = next := id + 1
    in
      TEqVar (id, ref Unbound)
    end

  fun freshNumeric ({next, ...} : context) =
    let
      val id = !next
      val _ = next := id + 1
    in
      TNumVar (id, ref Unbound)
    end

  fun freshNatural ({next, ...} : context) =
    let
      val id = !next
      val _ = next := id + 1
    in
      TNatVar (id, ref Unbound)
    end

  type natForm = int * ((int * tv ref) * int) list

  fun pureForm ((constant, variables) : natForm) : NatForm.t =
    (constant, List.map (fn ((id, _), coefficient) => (id, coefficient))
                  variables)

  fun cellsOf ((_, variables) : natForm) = variables

  fun rebuildForm (pure : NatForm.t, cells) : natForm =
    let
      fun cellOf id =
        case List.find (fn ((candidate, _), _) => candidate = id) cells of
          SOME (cell, _) => cell
        | NONE =>

            (id, ref Unbound)
      val (constant, variables) = pure
    in
      (constant,
       List.map (fn (id, coefficient) =>
                   (cellOf id, coefficient)) variables)
    end

  fun natFormTyOf ((constant, variables) : natForm) : ty =
    if List.null variables then TNat constant
    else TNatSum (constant, variables)

  fun addNatForms ((left : natForm), (right : natForm)) : natForm =
    rebuildForm (NatForm.add (pureForm left, pureForm right),
                 cellsOf left @ cellsOf right)

  fun scaleNatForm (factor, (form : natForm)) : natForm =
    rebuildForm (NatForm.scale (factor, pureForm form), cellsOf form)

  fun intLiteral ({nextLiteral, ...} : context) value =
    let
      val id = !nextLiteral
      val _ = nextLiteral := id + 1
    in
      TIntLit (id, value, ref Unbound)
    end

  fun floatLiteral ({nextLiteral, ...} : context) value =
    let
      val id = !nextLiteral
      val _ = nextLiteral := id + 1
    in
      TFloatLit (id, value, ref Unbound)
    end

  fun prune (TVar (id, cell)) =
        (case !cell of
           Link ty =>
             let val ty' = prune ty
             in cell := Link ty'; ty' end
         | Unbound => TVar (id, cell))
    | prune (TEqVar (id, cell)) =
        (case !cell of
           Link ty =>
             let val ty' = prune ty
             in cell := Link ty'; ty' end
         | Unbound => TEqVar (id, cell))
    | prune (TNumVar (id, cell)) =
        (case !cell of
           Link ty =>
             let val ty' = prune ty
             in cell := Link ty'; ty' end
         | Unbound => TNumVar (id, cell))
    | prune (TNatVar (id, cell)) =
        (case !cell of
           Link ty =>
             let val ty' = prune ty
             in cell := Link ty'; ty' end
         | Unbound => TNatVar (id, cell))
    | prune (TFloatLit (id, value, cell)) =
        (case !cell of
           Link ty =>
             let val ty' = prune ty
             in cell := Link ty'; ty' end
         | Unbound => TFloatLit (id, value, cell))
    | prune (TIntLit (id, value, cell)) =
        (case !cell of
           Link ty =>
             let val ty' = prune ty
             in cell := Link ty'; ty' end
         | Unbound => TIntLit (id, value, cell))
    | prune (TNatSum (constant, variables)) =
        let
          fun walk (((id, cell), coefficient), acc) =
            if coefficient = 0 then acc
            else
              case !cell of
                Link ty =>
                  addNatForms
                    (acc, scaleNatForm (coefficient, natFormOf ty))
              | Unbound =>
                  addNatForms (acc, (0, [((id, cell), coefficient)]))
          val resolved = List.foldl walk (constant, []) variables
        in
          natFormTyOf resolved
        end
    | prune ty = ty

  and natFormOf ty =
    case prune ty of
      TNat constant => (constant, [])
    | TNatSum (constant, variables) => (constant, variables)
    | TNatVar (id, cell) => (0, [((id, cell), 1)])
    | _ => (0, [])

  fun isNaturalTy ty =
    case natFormOf ty of
      (_, _ :: _) => true
    | _ =>
        (case prune ty of
           TNat _ => true
         | _ => false)

  fun natAdd (left, right) =
    natFormTyOf (addNatForms (natFormOf left, natFormOf right))

  fun natScale (factor, ty) =
    natFormTyOf (scaleNatForm (factor, natFormOf ty))

  fun occurs id ty =
    case prune ty of
      TVar (other, _) => id = other
    | TEqVar (other, _) => id = other
    | TNumVar (other, _) => id = other
    | TNatVar (other, _) => id = other
    | TNatSum (_, variables) =>
        List.exists (fn ((other, _), _) => id = other) variables
    | TFun (params, result) =>
        List.exists (fn param => occurs id param) params orelse occurs id result
    | TCon {fields, ...} =>
        List.exists (fn (_, fieldTy) => occurs id fieldTy) fields
    | TRecord fields =>
        List.exists (fn (_, fieldTy) => occurs id fieldTy) fields
    | TTuple fields =>
        List.exists (fn fieldTy => occurs id fieldTy) fields

    | TData _ => false
    | TDataApp (_, arguments) => List.exists (occurs id) arguments
    | TBorrow (inner, _, _) => occurs id inner
    | TConsume inner => occurs id inner
    | TAtMost inner => occurs id inner
    | TArray inner => occurs id inner
    | TMap inner => occurs id inner
    | _ => false

  fun isEqualityField ty =
    case prune ty of
      TString => false
    | TBorrow _ => false
    | TConsume _ => false
    | TAtMost _ => false
    | other => isEqualityType other

  and isEqualityType ty =
    case prune ty of
      TInt _ => true
    | TIntLit _ => true
    | TFloat _ => false
    | TFloatLit _ => false
    | TNumVar _ => false
    | TBool => true
    | TUnit => true
    | TToken => false
    | TResource => false
    | TString => true
    | TCPtr => false
    | TExternPtr _ => false
    | TCon {property, fields, ...} =>
        property = Copy andalso
        List.all (fn (_, fieldTy) => isEqualityField fieldTy) fields
    | TRecord _ => false
    | TTuple _ => false
    | TData (Data {property, ...}) => !property = Copy
    | TDataApp (Data {property, ...}, arguments) =>
        !property = Copy andalso List.all isEqualityField arguments

    | TBorrow (inner, _, _) =>
        (case prune inner of TString => true | _ => false)
    | TConsume inner =>
        (case prune inner of TString => true | _ => false)
    | TAtMost inner =>
        (case prune inner of TString => true | _ => false)
    | TArray _ => false
    | TMap _ => false
    | TNat _ => false
    | TNatVar _ => false
    | TNatSum _ => false
    | TVar _ => true
    | TEqVar _ => true
    | TFun _ => false

  fun constrainEquality context ty =
    case prune ty of
      TVar (_, cell) =>
        let val equality = freshEquality context in
          cell := Link equality;
          true
        end
    | TEqVar _ => true
    | other => isEqualityType other

  fun constrainNumeric context ty =
    case prune ty of
      TInt _ => true
    | TIntLit _ => true
    | TFloat _ => true
    | TFloatLit _ => true
    | TNumVar _ => true
    | TVar (_, cell) =>
        let val numeric = freshNumeric context in
          cell := Link numeric;
          true
        end
    | _ => false

  datatype natOutcome = NatSolved | NatImpossible | NatDeferred

  val natPending : (ty * ty) list ref = ref []

  fun natCellOf id (_, variables) =
    case List.find (fn ((candidate, _), _) => candidate = id) variables of
      SOME ((_, cell), _) => SOME cell
    | NONE => NONE

  fun trySolveNat (leftTy, rightTy) =
    let
      val left = natFormOf leftTy
      val right = natFormOf rightTy
    in
      case NatForm.solve (pureForm left, pureForm right) of
        NatForm.Satisfied => NatSolved
      | NatForm.Impossible => NatImpossible
      | NatForm.Deferred => NatDeferred
      | NatForm.Solved (id, value) =>
          (case natCellOf id left of
             SOME cell => (cell := Link (TNat value); NatSolved)
           | NONE =>
               (case natCellOf id right of
                  SOME cell => (cell := Link (TNat value); NatSolved)
                | NONE => NatImpossible))
    end

  fun unifyNatPair (leftTy, rightTy) =
    case trySolveNat (leftTy, rightTy) of
      NatSolved => true
    | NatImpossible => false
    | NatDeferred =>
        (natPending := (leftTy, rightTy) :: !natPending; true)

  fun flushNatPending () =
    let
      val pending = List.rev (!natPending)
      val _ = natPending := []
      fun pass (toSolve, progressed, kept, failed) =
        case toSolve of
          [] => (progressed, kept, failed)
        | pair :: rest =>
            (case trySolveNat pair of
               NatSolved => pass (rest, true, kept, failed)
             | NatImpossible => pass (rest, true, kept, pair :: failed)
             | NatDeferred => pass (rest, progressed, pair :: kept, failed))
      fun loop (toSolve, kept, failed) =
        let
          val (progressed, kept', failed') =
            pass (toSolve, false, [], failed)
          val allKept = kept @ kept'
        in
          if progressed andalso not (List.null allKept) then
            loop (List.rev allKept, [], failed')
          else (allKept, failed')
        end
      val (kept, failed) = loop (pending, [], [])
    in
      List.rev kept @ List.rev failed
    end

  fun clearNatPending () = natPending := []

  fun unify left right =
    case (prune left, prune right) of
      (TInt width1, TInt width2) => width1 = width2
    | (TIntLit (_, _, cell), TInt width) =>
        (cell := Link (TInt width); true)
    | (TInt width, TIntLit (_, _, cell)) =>
        (cell := Link (TInt width); true)
    | (TIntLit (id1, _, cell1), TIntLit (id2, _, cell2)) =>
        if id1 = id2 then true
        else (cell1 := Link (TIntLit (id2, Int64.fromInt 0, cell2)); true)
    | (TIntLit (_, _, cell), TFloat width) =>
        (cell := Link (TFloat width); true)
    | (TFloat width, TIntLit (_, _, cell)) =>
        (cell := Link (TFloat width); true)
    | (TFloat width1, TFloat width2) => width1 = width2
    | (TFloatLit (_, _, cell), TFloat width) =>
        (cell := Link (TFloat width); true)
    | (TFloat width, TFloatLit (_, _, cell)) =>
        (cell := Link (TFloat width); true)
    | (TFloatLit (id1, _, cell1), TFloatLit (id2, _, cell2)) =>
        if id1 = id2 then true
        else (cell1 := Link (TFloatLit (id2, 0.0, cell2)); true)
    | (TBool, TBool) => true
    | (TUnit, TUnit) => true
    | (TToken, TToken) => true
    | (TResource, TResource) => true
    | (TString, TString) => true
    | (TCPtr, TCPtr) => true
    | (TExternPtr name1, TExternPtr name2) => name1 = name2
    | (TArray inner1, TArray inner2) => unify inner1 inner2
    | (TMap inner1, TMap inner2) => unify inner1 inner2
    | (TCon {name = name1, ...}, TCon {name = name2, ...}) =>
        name1 = name2
    | (TData (Data {name = name1, ...}), TData (Data {name = name2, ...})) =>
        name1 = name2
    | (TDataApp (Data {name = name1, ...}, arguments1),
       TDataApp (Data {name = name2, ...}, arguments2)) =>
        name1 = name2 andalso
        List.length arguments1 = List.length arguments2 andalso
        List.all (fn (left, right) => unify left right)
          (ListPair.zip (arguments1, arguments2))

    | (TConsume inner1, TConsume inner2) => unify inner1 inner2

    | (TConsume inner, TVar (id, cell)) =>

        if occurs id (TConsume inner) then unify inner (TVar (id, cell))
        else (cell := Link (TConsume inner); true)
    | (TVar (id, cell), TConsume inner) =>
        if occurs id (TConsume inner) then unify (TVar (id, cell)) inner
        else (cell := Link (TConsume inner); true)
    | (TConsume inner, other) => unify inner other
    | (other, TConsume inner) => unify other inner

    | (TAtMost inner1, TAtMost inner2) => unify inner1 inner2
    | (TAtMost inner, TVar (id, cell)) =>
        if occurs id (TAtMost inner) then unify inner (TVar (id, cell))
        else (cell := Link (TAtMost inner); true)
    | (TVar (id, cell), TAtMost inner) =>
        if occurs id (TAtMost inner) then unify (TVar (id, cell)) inner
        else (cell := Link (TAtMost inner); true)
    | (TAtMost inner, other) => unify inner other
    | (other, TAtMost inner) => unify other inner
    | (TBorrow (inner1, mutable1, _), TBorrow (inner2, mutable2, _)) =>
        mutable1 = mutable2 andalso unify inner1 inner2
    | (TRecord fields1, TRecord fields2) => sameFields (fields1, fields2)
    | (TRecord fields1, TCon {fields = fields2, ...}) =>
        sameFields (fields1, fields2)
    | (TCon {fields = fields1, ...}, TRecord fields2) =>
        sameFields (fields1, fields2)
    | (TTuple fields1, TTuple fields2) =>
        List.length fields1 = List.length fields2 andalso
        List.all (fn (a, b) => unify a b) (ListPair.zip (fields1, fields2))
    | (TNumVar (id1, cell1), TNumVar (id2, cell2)) =>
        if id1 = id2 then true
        else (cell1 := Link (TNumVar (id2, cell2)); true)
    | (TNumVar (_, cell), (other as TInt _)) =>
        (cell := Link other; true)
    | (TNumVar (_, cell), (other as TFloat _)) =>
        (cell := Link other; true)
    | (TNumVar (_, cell), (other as TIntLit _)) =>
        (cell := Link other; true)
    | (TNumVar (_, cell), (other as TFloatLit _)) =>
        (cell := Link other; true)
    | ((other as TInt _), TNumVar (_, cell)) =>
        (cell := Link other; true)
    | ((other as TFloat _), TNumVar (_, cell)) =>
        (cell := Link other; true)
    | ((other as TIntLit _), TNumVar (_, cell)) =>
        (cell := Link other; true)
    | ((other as TFloatLit _), TNumVar (_, cell)) =>
        (cell := Link other; true)
    | (TVar (_, cell), TNumVar (id, cellEq)) =>
        (cell := Link (TNumVar (id, cellEq)); true)
    | (TNumVar (id, cellEq), TVar (_, cell)) =>
        (cell := Link (TNumVar (id, cellEq)); true)
    | (TEqVar (id1, cell1), TEqVar (id2, cell2)) =>
        if id1 = id2 then true
        else (cell1 := Link (TEqVar (id2, cell2)); true)
    | (TVar (_, cell), TEqVar (id, cellEq)) =>
        (cell := Link (TEqVar (id, cellEq)); true)
    | (TEqVar (id, cellEq), TVar (_, cell)) =>
        (cell := Link (TEqVar (id, cellEq)); true)
    | (TEqVar (id, cell), other) =>
        if isEqualityType other then
          if occurs id other then false
          else (cell := Link other; true)
        else false
    | (other, TEqVar (id, cell)) =>
        if isEqualityType other then
          if occurs id other then false
          else (cell := Link other; true)
        else false
    | (TNat left, TNat right) => left = right
    | (TNatVar (id1, cell1), TNatVar (id2, cell2)) =>
        if id1 = id2 then true
        else (cell1 := Link (TNatVar (id2, cell2)); true)
    | (TNatVar (id, cell), (other as TNat _)) =>
        if occurs id other then false else (cell := Link other; true)
    | ((other as TNat _), TNatVar (id, cell)) =>
        if occurs id other then false else (cell := Link other; true)
    | (TNatVar (id, cell), (other as TNatSum _)) =>
        if occurs id other then false
        else (cell := Link (natFormTyOf (natFormOf other)); true)
    | ((other as TNatSum _), TNatVar (id, cell)) =>
        if occurs id other then false
        else (cell := Link (natFormTyOf (natFormOf other)); true)
    | (TNatSum _, TNatSum _) => unifyNatPair (left, right)
    | (TNatSum _, TNat _) => unifyNatPair (left, right)
    | (TNat _, TNatSum _) => unifyNatPair (left, right)

    | (TNat _, TVar _) => false
    | (TVar _, TNat _) => false
    | (TNatVar _, TVar _) => false
    | (TVar _, TNatVar _) => false
    | (TNatSum _, TVar _) => false
    | (TVar _, TNatSum _) => false
    | (TVar (id1, cell1), TVar (id2, cell2)) =>
        if id1 = id2 then true
        else (cell1 := Link (TVar (id2, cell2)); true)
    | (TVar (id, cell), other) =>
        if occurs id other then false
        else (cell := Link other; true)
    | (other, TVar (id, cell)) =>
        if occurs id other then false
        else (cell := Link other; true)
    | (TFun (params1, result1), TFun (params2, result2)) =>
        List.length params1 = List.length params2
        andalso List.all (fn (a, b) => unify a b) (ListPair.zip (params1, params2))
        andalso unify result1 result2
    | _ => false

  and sameFields (left, right) =
    List.length left = List.length right andalso
    List.all
      (fn (name, ty) =>
        case List.find (fn (candidate, _) => candidate = name) right of
          SOME (_, other) => unify ty other
        | NONE => false)
      left

  fun concretize ty =
    case prune ty of
      TIntLit _ => TInt 32
    | TFloatLit _ => TFloat 64
    | TTuple fields => TTuple (List.map concretize fields)
    | TRecord fields =>
        TRecord (List.map (fn (name, fieldTy) => (name, concretize fieldTy)) fields)
    | TCon {name, property, fields} =>
        TCon
          { name = name
          , property = property
          , fields = List.map (fn (field, fieldTy) => (field, concretize fieldTy)) fields
          }
    | TDataApp (data, arguments) =>
        TDataApp (data, List.map concretize arguments)
    | TBorrow (inner, mutable, provenance) =>
        TBorrow (concretize inner, mutable, provenance)
    | TConsume inner => TConsume (concretize inner)
    | TAtMost inner => TAtMost (concretize inner)
    | TArray inner => TArray (concretize inner)
    | TMap inner => TMap (concretize inner)
    | TFun (params, result) =>
        TFun (List.map concretize params, concretize result)
    | other => other

  fun isConcrete ty =
    case prune ty of
      TVar _ => false
    | TEqVar _ => false
    | TNumVar _ => false
    | TNat _ => true
    | TNatVar _ => false
    | TNatSum _ => false
    | TInt _ => true
    | TIntLit _ => true
    | TFloat _ => true
    | TFloatLit _ => true
    | TBool => true
    | TUnit => true
    | TToken => true
    | TResource => true
    | TString => true
    | TCPtr => true
    | TExternPtr _ => true
    | TCon {fields, ...} =>
        List.all (fn (_, fieldTy) => isConcrete fieldTy) fields
    | TRecord fields =>
        List.all (fn (_, fieldTy) => isConcrete fieldTy) fields
    | TTuple fields =>
        List.all isConcrete fields

    | TData _ => true
    | TDataApp (_, arguments) => List.all isConcrete arguments
    | TBorrow (inner, _, _) => isConcrete inner
    | TConsume inner => isConcrete inner
    | TAtMost inner => isConcrete inner
    | TArray inner => isConcrete inner
    | TMap inner => isConcrete inner
    | TFun (params, result) =>
        List.all isConcrete params andalso isConcrete result

  fun joinProperties properties =
    List.foldl
      (fn (property, best) =>
        case (property, best) of
          (Linear, _) => Linear
        | (_, Linear) => Linear
        | (Affine, _) => Affine
        | (_, Affine) => Affine
        | _ => Copy)
      Copy
      properties

  fun isOnceFn ty =
    case prune ty of
      TConsume inner =>
        (case prune inner of
           TFun _ => true
         | _ => false)
    | _ => false

  fun isAtMostFn ty =
    case prune ty of
      TAtMost inner =>
        (case prune inner of
           TFun _ => true
         | _ => false)
    | _ => false

  fun isCallLimitedFn ty = isOnceFn ty orelse isAtMostFn ty

  fun propertyOf ty =
    case prune ty of
      TInt _ => Copy
    | TIntLit _ => Copy
    | TFloat _ => Copy
    | TFloatLit _ => Copy
    | TNumVar _ => Copy
    | TEqVar _ => Copy
    | TBool => Copy
    | TUnit => Copy
    | TToken => Linear
    | TResource => Affine
    | TString => Affine
    | TCPtr => Copy
    | TExternPtr _ => Copy
    | TCon {property, ...} => property
    | TRecord fields =>
        joinProperties
          (Affine :: List.map (fn (_, fieldTy) => propertyOf fieldTy) fields)
    | TTuple fields =>
        joinProperties (Affine :: List.map propertyOf fields)
    | TData (Data {property, ...}) => !property
    | TDataApp (Data {property, ...}, arguments) =>
        joinProperties (!property :: List.map propertyOf arguments)
    | TBorrow (_, false, _) => Copy
    | TBorrow (_, true, _) => Affine
    | TConsume inner =>

        (case prune inner of
           TFun _ => Linear
         | _ => propertyOf inner)
    | TAtMost inner =>

        (case prune inner of
           TFun _ => Affine
         | _ => propertyOf inner)
    | TArray _ => Affine
    | TMap _ => Affine
    | TFun _ => Copy
    | TNat _ => Copy
    | TNatVar _ => Copy
    | TNatSum _ => Copy
    | TVar _ => Affine

  datatype cloneProblem =
      CloneLinear
    | CloneArray
    | CloneMap
    | CloneUnique

  fun cloneHint cloneProblem =
    case cloneProblem of
      CloneLinear => "Linear values cannot be duplicated"
    | CloneArray => "use `array.copy_int` or copy the elements by hand"
    | CloneMap => "copy the keys and values by hand"
    | CloneUnique =>
        "the value has a single owner; cloning it would duplicate that owner"

  fun cloneOffender ty =
    let
      fun first [] = NONE
        | first (NONE :: rest) = first rest
        | first (result :: _) = result
      fun firstField fields =
        first (List.map (fn (_, fieldTy) => walk fieldTy) fields)
      and walk ty =
        case prune ty of
          TToken => SOME (prune ty, CloneLinear)
        | TResource => SOME (prune ty, CloneUnique)
        | TCPtr => SOME (prune ty, CloneUnique)
        | TExternPtr _ => SOME (prune ty, CloneUnique)
        | TArray _ => SOME (prune ty, CloneArray)
        | TMap _ => SOME (prune ty, CloneMap)
        | TTuple types => first (List.map walk types)
        | TRecord fields => firstField fields
        | TCon {property, fields, ...} =>
            if property = Linear then SOME (prune ty, CloneLinear)
            else firstField fields
        | TData (Data {property, ...}) =>
            if !property = Linear then SOME (prune ty, CloneLinear)
            else NONE
        | TDataApp (Data {property, ...}, arguments) =>
            (case first (List.map walk arguments) of
               SOME result => SOME result
             | NONE =>
                 if !property = Linear then SOME (prune ty, CloneLinear)
                 else NONE)

        | TBorrow _ => NONE
        | TConsume inner =>
            (case prune inner of
               TFun _ => SOME (prune ty, CloneLinear)
             | _ => walk inner)
        | TAtMost inner =>
            (case prune inner of
               TFun _ => SOME (prune ty, CloneUnique)
             | _ => walk inner)
        | _ => NONE
    in
      walk ty
    end

  fun intWidth ty =
    case prune ty of      TInt width => SOME width
    | TIntLit _ => SOME 32
    | _ => NONE

  fun bindIntLiteralWidth ty width =
    case prune ty of
      TIntLit (_, _, cell) => cell := Link (TInt width)
    | _ => ()

  fun widthToString width =
    if width = 32 then "int" else "int" ^ Int.toString width

  fun toString ty =
    case prune ty of
      TInt width => widthToString width
    | TIntLit _ => "int"
    | TFloat width =>
        if width = 64 then "float" else "float" ^ Int.toString width
    | TFloatLit _ => "float"
    | TNumVar (id, _) => "'n" ^ Int.toString id
    | TBool => "bool"
    | TUnit => "unit"
    | TToken => "token"
    | TResource => "resource"
    | TString => "string"
    | TCPtr => "c_ptr"
    | TExternPtr name => name
    | TArray inner =>
        let
          val text = toString inner
          val text =
            case prune inner of
              TTuple _ => "(" ^ text ^ ")"
            | TFun _ => "(" ^ text ^ ")"
            | _ => text
        in
          text ^ " array"
        end
    | TMap inner =>
        let
          val text = toString inner
          val text =
            case prune inner of
              TTuple _ => "(" ^ text ^ ")"
            | TFun _ => "(" ^ text ^ ")"
            | _ => text
        in
          text ^ " map"
        end
    | TCon {name, ...} => name
    | TRecord fields =>
        "{ " ^
        String.concatWith ", "
          (List.map (fn (field, fieldTy) => field ^ " : " ^ toString fieldTy) fields) ^
        " }"
    | TTuple fields =>
        String.concatWith " * " (List.map toString fields)
    | TData (Data {name, ...}) => name
    | TDataApp (Data {name, ...}, arguments) =>
        let
          val argumentText =
            case arguments of
              [argument] =>
                (case prune argument of
                   TTuple _ => "(" ^ toString argument ^ ")"
                 | TFun _ => "(" ^ toString argument ^ ")"
                 | _ => toString argument)
            | _ =>
                "(" ^ String.concatWith ", " (List.map toString arguments) ^ ")"
        in
          argumentText ^ " " ^ name
        end
    | TConsume inner =>
        (case prune inner of

           TFun (params, result) =>
             "consume (" ^ functionShapeWith toString (params, result) ^ ")"
         | _ => "consume " ^ toString inner)
    | TAtMost inner =>
        (case prune inner of
           TFun (params, result) =>
             "@(" ^ functionShapeWith toString (params, result) ^ ")"
         | _ => "@(" ^ toString inner ^ ")")
    | TBorrow (inner, mutable, provenance) =>
        "borrow " ^ (if mutable then "mut " else "") ^ toString inner ^
        (case provenance of
           NONE => ""
         | SOME index => " from " ^ Int.toString index)
    | TEqVar (id, _) => "''t" ^ Int.toString id
    | TNat value => Int.toString value
    | TNatVar (id, _) => "#t" ^ Int.toString id
    | TNatSum (constant, variables) =>
        NatForm.render
          (constant,
           List.map (fn ((id, _), coefficient) => (id, coefficient))
             variables)
    | TVar (id, _) => "'t" ^ Int.toString id
    | TFun (params, result) =>
        "(" ^ String.concatWith ", " (List.map toString params) ^ ") -> " ^
        toString result

  and functionShapeWith render (params, result) =
    let
      fun paramText param =
        let val text = render param in
          case prune param of
            TTuple _ => "(" ^ text ^ ")"
          | TFun _ => "(" ^ text ^ ")"
          | _ => text
        end
    in
      (case params of
         [param] => paramText param
       | _ => "(" ^ String.concatWith ", " (List.map paramText params) ^ ")") ^
      " -> " ^ render result
    end

  fun dedupVars vars =
    List.foldl
      (fn ((id, equality), acc) =>
        if List.exists (fn (candidate, _) => candidate = id) acc
        then acc
        else (id, equality) :: acc)
      []
      vars

  fun freeVars ty =
    case prune ty of
      TVar (id, _) => [(id, Ordinary)]
    | TEqVar (id, _) => [(id, Equality)]
    | TNumVar (id, _) => [(id, Numeric)]
    | TNatVar (id, _) => [(id, Natural)]
    | TNatSum (_, variables) =>
        dedupVars
          (List.map (fn ((id, _), _) => (id, Natural)) variables)
    | TFun (params, result) =>
        dedupVars
          (List.concat
             (List.map freeVars params @ [freeVars result]))
    | TCon {fields, ...} =>
        dedupVars
          (List.concat
             (List.map (fn (_, fieldTy) => freeVars fieldTy) fields))
    | TRecord fields =>
        dedupVars
          (List.concat
             (List.map (fn (_, fieldTy) => freeVars fieldTy) fields))
    | TTuple fields =>
        dedupVars (List.concat (List.map freeVars fields))
    | TBorrow (inner, _, _) => freeVars inner
    | TConsume inner => freeVars inner
    | TAtMost inner => freeVars inner
    | TArray inner => freeVars inner
    | TMap inner => freeVars inner
    | TData _ => []
    | TDataApp (_, arguments) =>
        dedupVars (List.concat (List.map freeVars arguments))
    | _ => []

  fun freeVarsOfTypes types = dedupVars (List.concat (List.map freeVars types))

  fun makeSubstitution context variables =
    List.map
      (fn (id, kind) =>
        ( id
        , case kind of
            Ordinary => fresh context
          | Equality => freshEquality context
          | Numeric => freshNumeric context
          | Natural => freshNatural context
        ))
      variables

  fun instantiateWith substitution ty =
    let
      fun lookup id =
        case List.find (fn (candidate, _) => candidate = id) substitution of
          SOME (_, replacement) => SOME replacement
        | NONE => NONE
      fun walk ty' =
        case prune ty' of
          TVar (id, _) =>
            (case lookup id of
               SOME replacement => replacement
             | NONE => ty')
        | TEqVar (id, _) =>
            (case lookup id of
               SOME replacement => replacement
             | NONE => ty')
        | TNumVar (id, _) =>
            (case lookup id of
               SOME replacement => replacement
             | NONE => ty')
        | TNatVar (id, _) =>
            (case lookup id of
               SOME replacement => replacement
             | NONE => ty')
        | TNatSum (constant, variables) =>
            let
              val initial : natForm = (constant, [])
              fun step (((id, cell), coefficient), acc) =
                let
                  val contribution =
                    case lookup id of
                      SOME replacement =>
                        scaleNatForm (coefficient, natFormOf replacement)
                    | NONE => (0, [((id, cell), coefficient)])
                in
                  addNatForms (acc, contribution)
                end
            in
              natFormTyOf (List.foldl step initial variables)
            end
        | TFun (params, result) =>
            TFun (List.map walk params, walk result)
        | TCon {name, property, fields} =>
            TCon
              { name = name
              , property = property
              , fields = List.map (fn (field, fieldTy) => (field, walk fieldTy)) fields
              }
        | TRecord fields =>
            TRecord (List.map (fn (field, fieldTy) => (field, walk fieldTy)) fields)
        | TTuple fields => TTuple (List.map walk fields)
        | TDataApp (data, arguments) =>
            TDataApp (data, List.map walk arguments)
        | TBorrow (inner, mutable, provenance) =>
            TBorrow (walk inner, mutable, provenance)
        | TConsume inner => TConsume (walk inner)
        | TAtMost inner => TAtMost (walk inner)
        | TArray inner => TArray (walk inner)
        | TMap inner => TMap (walk inner)
        | _ => ty'
    in
      walk ty
    end

  fun instantiate context variables ty =
    instantiateWith (makeSubstitution context variables) ty

  fun instantiateParameters parameters arguments ty =
    let
      fun paramId parameter =
        case prune parameter of
          TVar (id, _) => id
        | TEqVar (id, _) => id
        | TNumVar (id, _) => id
        | TNatVar (id, _) => id
        | _ => ~1
      val substitution =
        ListPair.map
          (fn (parameter, argument) => (paramId parameter, argument))
          (parameters, arguments)
    in
      instantiateWith substitution ty
    end

  fun instantiateData (Data {params, ...}) arguments ty =
    let
      fun paramId param =
        case prune param of
          TVar (id, _) => id
        | TEqVar (id, _) => id
        | TNumVar (id, _) => id
        | TNatVar (id, _) => id
        | _ => ~1
      val substitution =
        ListPair.map
          (fn (param, argument) => (paramId param, argument))
          (params, arguments)
    in
      instantiateWith substitution ty
    end

  fun instantiateSignature context variables params result =
    let val substitution = makeSubstitution context variables in
      ( List.map (instantiateWith substitution) params
      , instantiateWith substitution result
      )
    end

  fun sameConsumeConventions left right =
    case (prune left, prune right) of
      (TVar _, _) => true
    | (_, TVar _) => true
    | (TEqVar _, _) => true
    | (_, TEqVar _) => true
    | (TNumVar _, _) => true
    | (_, TNumVar _) => true
    | (TConsume inner1, TConsume inner2) =>
        sameConsumeConventions inner1 inner2
    | (TConsume _, _) => false
    | (_, TConsume _) => false
    | (TAtMost inner1, TAtMost inner2) =>
        sameConsumeConventions inner1 inner2
    | (TAtMost _, _) => false
    | (_, TAtMost _) => false
    | (TFun (params1, result1), TFun (params2, result2)) =>
        List.length params1 = List.length params2 andalso
        ListPair.all (fn (left, right) => sameConsumeConventions left right) (params1, params2) andalso
        sameConsumeConventions result1 result2
    | (TArray inner1, TArray inner2) =>
        sameConsumeConventions inner1 inner2
    | (TMap inner1, TMap inner2) =>
        sameConsumeConventions inner1 inner2
    | (TTuple fields1, TTuple fields2) =>
        List.length fields1 = List.length fields2 andalso
        ListPair.all (fn (left, right) => sameConsumeConventions left right) (fields1, fields2)
    | (TRecord fields1, TRecord fields2) =>
        recordConventions (fields1, fields2)
    | (TRecord fields1, TCon {fields = fields2, ...}) =>
        recordConventions (fields1, fields2)
    | (TCon {fields = fields1, ...}, TRecord fields2) =>
        recordConventions (fields1, fields2)
    | (TCon {name = name1, fields = fields1, ...},
       TCon {name = name2, fields = fields2, ...}) =>
        name1 = name2 andalso recordConventions (fields1, fields2)
    | (TDataApp (_, arguments1), TDataApp (_, arguments2)) =>
        List.length arguments1 = List.length arguments2 andalso
        ListPair.all (fn (left, right) => sameConsumeConventions left right) (arguments1, arguments2)
    | (TBorrow (inner1, _, _), TBorrow (inner2, _, _)) =>
        sameConsumeConventions inner1 inner2
    | _ => true

  and recordConventions (fields1, fields2) =
    List.all
      (fn (name, fieldTy1) =>
        case List.find (fn (candidate, _) => candidate = name) fields2 of
          SOME (_, fieldTy2) => sameConsumeConventions fieldTy1 fieldTy2
        | NONE => true)
      fields1

  fun containsBorrow ty =
    let
      fun loop visited ty =
        case prune ty of
          TBorrow _ => true
        | TConsume inner => loop visited inner
        | TAtMost inner => loop visited inner
        | TArray inner => loop visited inner
        | TMap inner => loop visited inner
        | TRecord fields =>
            List.exists (fn (_, fieldTy) => loop visited fieldTy) fields
        | TTuple fields => List.exists (loop visited) fields
        | TCon {fields, ...} =>
            List.exists (fn (_, fieldTy) => loop visited fieldTy) fields
        | TData (Data {name, constructors, ...}) =>
            not (List.exists (fn candidate => candidate = name) visited) andalso
            let
              val next = name :: visited
              fun constructorHasBorrow (_, NONE) = false
                | constructorHasBorrow (_, SOME fieldTy) =
                    loop next fieldTy
            in
              List.exists constructorHasBorrow (!constructors)
            end
        | TDataApp (Data {name, params, constructors, ...}, arguments) =>
            not (List.exists (fn candidate => candidate = name) visited) andalso
            let
              val next = name :: visited
              fun constructorHasBorrow (_, NONE) = false
                | constructorHasBorrow (_, SOME fieldTy) =
                    loop next (instantiateParameters params arguments fieldTy)
            in
              List.exists constructorHasBorrow (!constructors)
            end
        | _ => false
    in
      loop [] ty
    end

  fun payloadFields ty =
    case prune ty of
      TCon {fields, ...} => SOME fields
    | TRecord fields => SOME fields
    | _ => NONE

  fun commonFields constructors =
    let
      fun intersect (current, fields) =
        List.filter
          (fn (name, ty) =>
            case List.find (fn (candidate, _) => candidate = name) current of
              SOME (_, previous) => unify previous ty
            | NONE => false)
          fields
      fun loop ([], result) = result
        | loop ((_, NONE) :: _, _) = NONE
        | loop ((_, SOME payload) :: rest, result) =
            (case payloadFields payload of
               NONE => NONE
             | SOME fields =>
                 let
                   val next =
                     case result of
                       NONE => SOME fields
                     | SOME current => SOME (intersect (current, fields))
                 in
                   (case next of
                      NONE => NONE
                    | SOME _ => loop (rest, next))
                 end)
    in
      loop (constructors, NONE)
    end

  fun commonField field constructors =
    case commonFields constructors of
      NONE => NONE
    | SOME fields =>
        (case List.find (fn (name, _) => name = field) fields of
           SOME (_, ty) => SOME ty
         | NONE => NONE)

  fun dataCommonFields (data as Data {constructors, ...}) arguments =
    commonFields
      (List.map
         (fn (name, argument) =>
           (name, Option.map (instantiateData data arguments) argument))
         (!constructors))

  fun dataCommonField field (data as Data {constructors, ...}) arguments =
    commonField field
      (List.map
         (fn (name, argument) =>
           (name, Option.map (instantiateData data arguments) argument))
         (!constructors))

  fun propertyToString Copy = "Copy"
    | propertyToString Affine = "Affine"
    | propertyToString Linear = "Linear"
end
