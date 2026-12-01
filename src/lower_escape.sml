structure LowerEscape =
struct
  open LowerEscapeSummary
  open LowerBuiltins

val currentEscapeFunction = ref ""

fun escapeCallees (environment, expression) =
  case expression of
    Ir.Closure (name, _) => [name]
  | Ir.ClosureRef (name, _) => [name]
  | Ir.Var (variable, _, _) =>
      (case lookupEscapeBinding (environment, variable) of
         SOME (EscapeBinding (_, definitionEnvironment, definition)) =>
           escapeCallees (definitionEnvironment, definition)
       | NONE => parameterCalleesOf (!currentEscapeFunction, variable))
  | Ir.If (_, thenBranch, elseBranch, _) =>
      unionNames
        ( escapeCallees (environment, thenBranch)
        , escapeCallees (environment, elseBranch)
        )
  | _ => []

fun markSite site markCalls environment expression =
  case expression of
    Ir.Ctor (_, _, argument, _, siteRef) =>
      ( (case site of
           SOME selected => setSite siteRef selected
         | NONE => ())
      ; case argument of
          SOME value => markSite site markCalls environment value
        | NONE => ()
      )
  | Ir.Var (name, ty, _) =>

      if not (hasPointers ty) then ()
      else
        (case lookupEscapeBinding (environment, name) of
           SOME (EscapeBinding (_, definitionEnvironment, definition)) =>
             markSite site markCalls definitionEnvironment definition
         | NONE => ())
  | Ir.Call (name, arguments, resultTy, escapes) =>
      markCallSite (markCalls, environment, name, arguments, escapes)
  | Ir.StringBuiltin (name, arguments, _, siteRef) =>
      ( if LowerBuiltins.stringProduces name then
          setSite siteRef
            (if LowerBuiltins.stringProducesEscaping name then
               Ir.Destination
             else
               case site of
                 SOME selected => selected
               | NONE => Ir.Current)
        else ()
      ; List.app
          (fn (argument, _) => markSite NONE false environment argument)
          arguments
      )
  | Ir.BytesBuiltin (name, arguments, _, siteRef) =>
      ( if LowerBuiltins.bytesProducesString name
           orelse LowerBuiltins.bytesProducesArray name then
          setSite siteRef
            (case site of
               SOME selected => selected
             | NONE => Ir.Current)
        else ()
      ; List.app
          (fn (argument, _) => markSite NONE false environment argument)
          arguments
      )
  | Ir.SysBuiltin (_, arguments, _) =>
      List.app (markSite NONE false environment) arguments
  | Ir.MapBuiltin (name, arguments, _, siteRef) =>
      markMapBuiltinSite (site, environment, name, arguments, siteRef)
  | Ir.ArrayBuiltin (name, arguments, _, siteRef) =>
      markArrayBuiltinSite (site, environment, name, arguments, siteRef)
  | Ir.Tuple (values, _) =>
      List.app (markSite site markCalls environment) values
  | Ir.Record (fields, _) =>
      List.app
        (fn (_, value) => markSite site markCalls environment value)
        fields
  | Ir.Field (base, _, ty) =>
      if not (hasPointers ty) then () else markSite site markCalls environment base
  | Ir.TupleIndex (base, _, ty) =>
      if not (hasPointers ty) then () else markSite site markCalls environment base
  | Ir.Bin (operator, left, right, ty, siteRef) =>
      if operator = "^" then
        ( setSite siteRef
            (case site of
               SOME selected => selected
             | NONE => Ir.Current)
        ; markSite NONE false environment left
        ; markSite NONE false environment right
        )
      else if not (hasPointers ty) then

        ( markSite NONE false environment left
        ; markSite NONE false environment right
        )
      else
        ( markSite site markCalls environment left
        ; markSite site markCalls environment right
        )
  | Ir.Neg (operand, _) =>
      markSite site markCalls environment operand
  | Ir.If (condition, thenBranch, elseBranch, _) =>
      ( markSite (SOME Ir.Current) false environment condition
      ; markSite site markCalls environment thenBranch
      ; markSite site markCalls environment elseBranch
      )
  | Ir.Let (bindings, body, _) =>
      let
        fun extend (binding, environment) =
          case binding of
            (name, _, value) =>
              let
                val _ = markSite NONE false environment value
              in
                EscapeBinding (name, environment, value) :: environment
              end
        val extended = List.foldl extend environment bindings
      in
        markSite site markCalls extended body
      end
  | Ir.Match (scrutinee, branches, ty) =>
      markMatchSite (site, markCalls, environment, scrutinee, branches, ty)
  | Ir.Borrow (_, operand, _) =>
      markSite site markCalls environment operand
  | Ir.Copy (operand, _) =>
      markSite site markCalls environment operand
  | Ir.Closure _ => ()
  | Ir.ClosureRef _ => ()
  | Ir.MakeClosure {captures, ...} =>

      List.app (markSite (SOME Ir.Root) true environment) captures
  | Ir.Reset (_, body) => markSite site markCalls environment body
  | Ir.Release (_, body) => markSite site markCalls environment body
  | Ir.Apply (callee, arguments, _) =>
      markApplySite (environment, callee, arguments)
  | _ => ()

and markCallSite (markCalls, environment, name, arguments, escapes) =
  if isBuiltinCall name then
    List.app (markSite NONE false environment) arguments
  else
    let
      val _ = if markCalls then escapes := true else ()

      fun argumentSite index =
        if not markCalls then SOME Ir.Current
        else if calleeKeeps (name, index) then SOME Ir.Destination
        else SOME Ir.Current
      fun loop (index, remaining) =
        case remaining of
          [] => ()
        | argument :: rest =>
            ( markSite (argumentSite index) markCalls environment argument
            ; loop (index + 1, rest)
            )
    in
      loop (0, arguments)
    end

and markMapBuiltinSite (site, environment, name, arguments, siteRef) =
  let
    val allocates =
      (name = "map_new" orelse name = "map_keys" orelse
       name = "map_keys_borrow")
    val _ =
      if allocates then
        setSite siteRef
          (case site of
             SOME selected => selected
           | NONE => Ir.Current)
      else ()
    fun markArgument (index, (argument, _)) =

      if name = "map_set" andalso (index = 1 orelse index = 2) then
        markSite (SOME Ir.Destination) true environment argument
      else
        markSite NONE false environment argument
    fun loop (index, remaining) =
      case remaining of
        [] => ()
      | argument :: rest =>
          ( markArgument (index, argument)
          ; loop (index + 1, rest)
          )
  in
    loop (0, arguments)
  end

and markArrayBuiltinSite (site, environment, name, arguments, siteRef) =
  let
    val allocates =
      case LowerBuiltins.arrayColor name of
        SOME LowerBuiltins.ArrayAlloc => true
      | SOME LowerBuiltins.ArrayAllocRooted => true
      | SOME LowerBuiltins.ArrayAllocUninit => true
      | _ => false
    val _ =
      if allocates then
        setSite siteRef
          (case site of
             SOME selected => selected
           | NONE => Ir.Current)
      else ()
    val escapedStore =
      if LowerBuiltins.arrayEscapesStoredValue name then
        LowerBuiltins.arrayStoreIndex name
      else
        NONE
    fun markArgument (index, argument) =
      if escapedStore = SOME index then
        let
          val storeSite =
            if name = "array_make" then
              (case site of
                 SOME selected => SOME selected
               | NONE => SOME Ir.Current)
            else SOME Ir.Destination
        in
          markSite storeSite true environment argument
        end
      else
        markSite NONE false environment argument
    fun loop (index, remaining) =
      case remaining of
        [] => ()
      | argument :: rest =>
          ( markArgument (index, argument)
          ; loop (index + 1, rest)
          )
  in
    loop (0, arguments)
  end

and markMatchSite (site, markCalls, environment, scrutinee, branches, ty) =
  let

    val carries = hasPointers ty
    val innerSite = if carries then site else NONE
    val innerMark = carries andalso markCalls
  in
    markSite innerSite innerMark environment scrutinee;
    List.app
      (fn (pattern, guard, body, _) =>
        let
          fun addName (name, environment) =
            EscapeBinding (name, environment, scrutinee) ::
            environment
          val extended =
            List.foldl addName environment (irPatternNames pattern)
          val _ =
            case guard of
              NONE => ()
            | SOME condition =>
                markSite NONE false extended condition
        in
          markSite innerSite innerMark extended body
        end)
      branches
  end

and markApplySite (environment, callee, arguments) =

  ( markSite (SOME Ir.Current) false environment callee
  ; let
      val names = escapeCallees (environment, callee)
      fun argumentSite index =
        if List.null names then
          SOME (if opaqueApplyBorrowArg (callee, index)
                then Ir.Current else Ir.Destination)
        else if List.exists
                  (fn name => calleeKeeps (name, index)) names
        then SOME Ir.Destination
        else SOME Ir.Current
      fun loop (index, remaining) =
        case remaining of
          [] => ()
        | argument :: rest =>
            ( markSite (argumentSite index) true environment argument
            ; loop (index + 1, rest)
            )
    in
      loop (0, arguments)
    end
  )

fun forceEscaping environment expression =
  markSite (SOME Ir.Destination) true environment expression

fun markCurrent environment expression =
  markSite (SOME Ir.Current) false environment expression

fun traverse environment expression =
  markSite NONE false environment expression

fun markFunction ({name, result, body, ...} : Ir.funDef) =
  let val _ = currentEscapeFunction := name in
  case result of
    Ir.Int _ => traverse [] body
  | Ir.Float _ => traverse [] body
  | Ir.Bool => traverse [] body
  | Ir.Unit => traverse [] body
  | Ir.TToken => traverse [] body
  | Ir.TResource => traverse [] body
  | _ => forceEscaping [] body
  end

fun markTailCalls functionName environment expression =
  case expression of
    Ir.Call (name, arguments, _, escapes) =>
      if name = functionName then
        ( escapes := true
        ; List.app
            (markSite (SOME Ir.Destination) true environment)
            arguments
        )
      else ()
  | Ir.Let (bindings, body, _) =>
      let
        fun extend (binding, environment) =
          case binding of
            (name, _, value) =>
              EscapeBinding (name, environment, value) :: environment
        val extended = List.foldl extend environment bindings
      in
        markTailCalls functionName extended body
      end
  | Ir.If (_, thenBranch, elseBranch, _) =>
      ( markTailCalls functionName environment thenBranch
      ; markTailCalls functionName environment elseBranch
      )
  | Ir.Match (scrutinee, branches, _) =>
      List.app
        (fn (pattern, _, body, _) =>
           let
             fun addName (name, environment) =
               EscapeBinding (name, environment, scrutinee) ::
               environment
             val extended =
               List.foldl addName environment (irPatternNames pattern)
           in
             markTailCalls functionName extended body
           end)
        branches
  | _ => ()

fun markFunctionTailCalls ({name, body, ...} : Ir.funDef) =
  markTailCalls name [] body

fun annotate functions =
  ( parameterCallees := computeParameterCallees functions
  ; summaries := computeSummaries functions
  ; List.app markFunction functions
  ; List.app markFunctionTailCalls functions)

end
