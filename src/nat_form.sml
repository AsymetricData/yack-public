structure NatForm =
struct

  type t = int * (int * int) list

  val zero : t = (0, [])

  fun constant value : t = (value, [])

  fun normalize (constant, variables) : t =
    let
      fun insert ((id, coefficient), []) = [(id, coefficient)]
        | insert ((id, coefficient), (other, current) :: rest) =
            if id = other then (other, current + coefficient) :: rest
            else if id < other then
              (id, coefficient) :: (other, current) :: rest
            else (other, current) :: insert ((id, coefficient), rest)
      val merged =
        List.foldl (fn (pair, acc) => insert (pair, acc)) [] variables
      val kept = List.filter (fn (_, coefficient) => coefficient <> 0) merged
    in
      (constant, kept)
    end

  fun add ((leftConstant, leftVariables), (rightConstant, rightVariables)) =
    normalize (leftConstant + rightConstant, leftVariables @ rightVariables)

  fun scale (factor, (constant, variables)) =
    normalize (factor * constant,
               List.map (fn (id, coefficient) => (id, factor * coefficient))
                 variables)

  fun subtract (left, right) = add (left, scale (~1, right))

  fun isConstant (_, variables) = List.null variables

  fun constantValue (constant, variables) =
    if List.null variables then SOME constant else NONE

  datatype solution =
      Solved of int * int
    | Satisfied
    | Impossible
    | Deferred

  fun solve (left, right) =
    let
      val (constant, variables) = subtract (left, right)
    in
      case variables of
        [] => if constant = 0 then Satisfied else Impossible
      | [(id, coefficient)] =>
          let
            val rhs = ~constant
            val value = rhs div coefficient
          in
            if rhs mod coefficient = 0 andalso value >= 0 then
              Solved (id, value)
            else
              Impossible
          end
      | _ => Deferred
    end

  fun render (constant, variables) =
    let
      fun variable id = "#t" ^ Int.toString id
      fun term (id, coefficient) =
        if coefficient = 1 then variable id
        else Int.toString coefficient ^ " * " ^ variable id
      val terms = List.map term variables
      val terms =
        if constant = 0 then terms
        else if constant > 0 then terms @ [Int.toString constant]
        else terms @ ["- " ^ Int.toString (~constant)]
    in
      case terms of
        [] => "0"
      | _ => String.concatWith " + " terms
    end
end
