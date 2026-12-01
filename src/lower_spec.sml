structure LowerSpec =
struct
  fun instantiate (cx : LowerCtx.t) substitution ty =
    Types.concretize (Types.instantiateWith substitution ty)

  fun deriveCallSubstitution (cx : LowerCtx.t) callerSubstitution
      (sigInfo : Check.funSig) (callInfo : Check.callInfo) =
    let
      val variables = !(#generalized sigInfo)
      val freshSubstitution = Types.makeSubstitution (#context cx) variables
      val freshParams =
        List.map
          (Types.instantiateWith freshSubstitution)
          (#params sigInfo)
      val freshResult =
        Types.instantiateWith freshSubstitution (#result sigInfo)
      val callParams =
        List.map
          (fn ty =>
            Types.concretize
              (Types.instantiateWith callerSubstitution ty))
          (#params callInfo)
      val callResult =
        Types.concretize
          (Types.instantiateWith callerSubstitution (#result callInfo))
      val paramsOk =
        List.length freshParams = List.length callParams andalso
        List.all
          (fn (left, right) => Types.unify left right)
          (ListPair.zip (freshParams, callParams))
      val resultOk = Types.unify freshResult callResult
    in
      if paramsOk andalso resultOk then
        List.map
          (fn (id, ty) => (id, Types.concretize ty))
          freshSubstitution
      else []
    end

  fun freshLambdaName (cx : LowerCtx.t) (span : Diag.span) =
    let
      val lambdaCounter = #lambdaCounter cx
      val index = !lambdaCounter
      val _ = lambdaCounter := index + 1
      val {start = {file, offset, ...}, ...} = span
    in
      "yack_lambda_" ^ Int.toString file ^ "_" ^
      Int.toString offset ^ "_" ^ Int.toString index
    end

  fun findSubstitution (cx : LowerCtx.t) id substitution =
    case List.find (fn (candidate, _) => candidate = id) substitution of
      SOME (_, ty) => SOME ty
    | NONE => NONE

  fun completeSubstitution (cx : LowerCtx.t) (sigInfo : Check.funSig)
      substitution =
    let
      val variables = !(#generalized sigInfo)
      val complete =
        List.all
          (fn (id, _) =>
            case findSubstitution cx id substitution of
              SOME _ => true
            | NONE => false)
          variables
      val concrete =
        List.all
          (fn (_, ty) => Types.isConcrete (Types.concretize ty))
          substitution
    in
      complete andalso concrete
    end

  fun specializationSuffix (cx : LowerCtx.t) (sigInfo : Check.funSig)
      substitution =
    String.concatWith "_"
      (List.map
         (fn (id, _) =>
           case findSubstitution cx id substitution of
             SOME ty => LowerTypes.typeSuffix ty
           | NONE => "any")
         (!(#generalized sigInfo)))

  fun specializationName (cx : LowerCtx.t) name (sigInfo : Check.funSig)
      substitution =
    let
      val suffix = specializationSuffix cx sigInfo substitution
      val base = LowerTypes.symbolName name
    in
      if suffix = "" then base
      else base ^ "__" ^ suffix
    end

  fun valueSubstitutionSuffix (cx : LowerCtx.t) values =
    if List.null values then ""
    else
      "__hof" ^
      String.concatWith "_"
        (List.map
           (fn (index, target) =>
             Int.toString index ^ "_" ^ LowerTypes.sanitize target)
           values)

  fun specializationNameWithValues (cx : LowerCtx.t) name
      (sigInfo : Check.funSig) substitution values =
    specializationName cx name sigInfo substitution ^
    valueSubstitutionSuffix cx values

  fun schedule (cx : LowerCtx.t) (name, substitution, values) =
    case LowerLookup.lookupFunction cx name of
      NONE => ()
    | SOME (_, sigInfo) =>
        let
          val seen = #seen cx
          val queue = #queue cx
          val key =
            specializationNameWithValues cx name sigInfo substitution values
        in
          if StringSet.insert (seen, key) then
            queue := (name, substitution, values) :: !queue
          else ()
        end

  fun packageOfFunction name =
    if not (String.isPrefix "$" name) then ""
    else
      case String.fields (fn ch => ch = #".") (String.extract (name, 1, NONE)) of
        [] => ""
      | first :: _ => first

  fun registerExtern (cx : LowerCtx.t)
      (symbol, package, library, parameters, result, span) =
    let
      val externDeclarations = #externDeclarations cx
      fun libraryName NONE = "libc"
        | libraryName (SOME name) = name
    in
      case List.find
             (fn (declaration : Ir.externDecl) =>
               #symbol declaration = symbol)
             (!externDeclarations) of
        NONE =>
          externDeclarations :=
            { symbol = symbol
            , package = package
            , library = library
            , parameters = parameters
            , result = result
            } :: !externDeclarations
      | SOME previous =>
          if #library previous = library then ()
          else
            LowerReport.report cx "E3051"
              ("C symbol `" ^ symbol ^ "` is declared from both `" ^
               libraryName (#library previous) ^ "` and `" ^
               libraryName library ^ "`")
              span
              [ "The first declaration is in package `" ^
                #package previous ^ "`."
              ]
              [ "Use the same `from \"...\"` for every declaration of `" ^
                symbol ^ "`"
              ]
    end
end
