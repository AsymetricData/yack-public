structure LambdaSpec =
struct
  exception SpecializationError of string * string list

  fun specialize (program : Ast.program) =
    let
      val counter = ref 0
      val diagnostics = ref []
      val generated = ref ([] : Ast.decl list)

      val memo = ref ([] : (string * int * string * string) list)

      val lambdaMemo = ref ([] : (Diag.span * string) list)
      val specializedNames = ref ([] : string list)

      val lambdaCaptures = ref ([] : (string * (string * Diag.span) list) list)
      val () = CaptureOrigins.reset ()

      val captureAnnotations = ref ([] : (string * Ast.ty option) list)

      val recordFieldsByName =
        ref ([] : (string * (string * Ast.ty) list) list)
      val aliasesByName =
        ref ([] : (string * (string * bool) list * Ast.ty) list)

      val constructorsByName =
        ref ([] : (string * string * Ast.typeParam list
                   * Ast.ty option) list)
      val () =
        List.app
          (fn Ast.DType {name, fields, ...} =>
             recordFieldsByName := (name, fields) :: !recordFieldsByName
           | Ast.DAlias {name, params, body, ...} =>
             aliasesByName := (name, params, body) :: !aliasesByName
           | Ast.DDatatype {name, params, constructors, ...} =>
             List.app
               (fn (constructor, argument) =>
                  constructorsByName :=
                    (constructor, name, params, argument) ::
                    !constructorsByName)
               constructors
           | _ => ())
          program

      type rewrite = {param : string, lam : string, captures : string list}

      datatype argument =
          Known of rewrite * int
        | Fresh of int

      fun fresh prefix =
        let
          val index = !counter
          val _ = counter := index + 1
        in
          prefix ^ "." ^ Int.toString index
        end

      fun isIn name names = List.exists (fn candidate => candidate = name) names

      fun report code message span notes hints =
        let val cell = diagnostics in
          cell := Diag.error (code, message, span, notes, hints) :: !cell
        end

      fun findFunction name =
        let
          fun scan [] = NONE
            | scan (Ast.DFun (parts as {name = candidate, ...}) :: rest) =
                if candidate = name then SOME parts else scan rest
            | scan (_ :: rest) = scan rest
        in
          case scan program of
            SOME parts => SOME parts
          | NONE => scan (!generated)
        end

      fun dropIndex (values, index) =
        let
          fun loop (_, []) = []
            | loop (current, value :: rest) =
                if current = index then loop (current + 1, rest)
                else value :: loop (current + 1, rest)
        in
          loop (0, values)
        end

      fun findIndex matching values =
        let
          fun loop (_, []) = NONE
            | loop (index, value :: rest) =
                if matching value then SOME index else loop (index + 1, rest)
        in
          loop (0, values)
        end

      fun hasTypeVar ty =
        case ty of
          Ast.TyInt _ => false
        | Ast.TyFloat _ => false
        | Ast.TyBool => false
        | Ast.TyUnit => false
        | Ast.TyToken => false
        | Ast.TyResource => false
        | Ast.TyString => false
        | Ast.TyName _ => false
        | Ast.TyTuple types => List.exists hasTypeVar types
        | Ast.TyRecord fields =>
            List.exists (fn (_, field) => hasTypeVar field) fields
        | Ast.TyBorrow (_, _, inner, _) => hasTypeVar inner
        | Ast.TyApp (_, inner) => hasTypeVar inner
        | Ast.TyNat _ => false
        | Ast.TyNatVar _ => false
        | Ast.TyNatAdd (left, right) =>
            hasTypeVar left orelse hasTypeVar right
        | Ast.TyNatMul (_, inner) => hasTypeVar inner
        | Ast.TyVar _ => true
        | Ast.TyConsume (_, inner) => hasTypeVar inner
        | Ast.TyAtMostOnce inner => hasTypeVar inner
        | Ast.TyFun (parameters, result) =>
            List.exists hasTypeVar parameters orelse hasTypeVar result

      fun annotationOf name =
        case List.find (fn (candidate, _) => candidate = name)
               (!captureAnnotations) of
          SOME (_, SOME ty) => if hasTypeVar ty then NONE else SOME ty
        | _ => NONE

      fun captureArgs (base, captures) =
        List.map (fn name => Ast.EVar (name, Diag.syntheticSpan base)) captures

      fun captureParams (base, captures) =
        List.map
          (fn name =>
            {name = name, annot = NONE, span = Diag.syntheticSpan base})
          captures

      fun respanParam (param : Ast.param) =
        { name = #name param
        , annot = #annot param
        , span = Diag.syntheticSpan (#span param)
        }

      fun respanExpr expression =
        let
          fun part item =
            case item of
              Ast.IText text => Ast.IText text
            | Ast.IExpr inner => Ast.IExpr (respanExpr inner)
          fun branch (pattern, guard, body) =
            ( respanPattern pattern
            , Option.map respanExpr guard
            , respanExpr body
            )
        in
          case expression of
            Ast.EExt _ => raise Fail "lambda_spec: unexpanded extension"
          | Ast.EInt (value, span) => Ast.EInt (value, Diag.syntheticSpan span)
          | Ast.ENat (name, span) =>
              Ast.ENat (name, Diag.syntheticSpan span)
          | Ast.EFloat (value, span) =>
              Ast.EFloat (value, Diag.syntheticSpan span)
          | Ast.EString (text, span) =>
              Ast.EString (text, Diag.syntheticSpan span)
          | Ast.EInterp (parts, span) =>
              Ast.EInterp (List.map part parts, Diag.syntheticSpan span)
          | Ast.EBool (value, span) =>
              Ast.EBool (value, Diag.syntheticSpan span)
          | Ast.EUnit span => Ast.EUnit (Diag.syntheticSpan span)
          | Ast.EVar (name, span) => Ast.EVar (name, Diag.syntheticSpan span)
          | Ast.ECall (name, arguments, span) =>
              Ast.ECall
                ( name
                , List.map respanExpr arguments
                , Diag.syntheticSpan span
                )
          | Ast.EBin (operator, left, right, span) =>
              Ast.EBin
                ( operator
                , respanExpr left
                , respanExpr right
                , Diag.syntheticSpan span
                )
          | Ast.ENeg (operand, span) =>
              Ast.ENeg (respanExpr operand, Diag.syntheticSpan span)
          | Ast.EIf (condition, thenBranch, elseBranch, span) =>
              Ast.EIf
                ( respanExpr condition
                , respanExpr thenBranch
                , respanExpr elseBranch
                , Diag.syntheticSpan span
                )
          | Ast.ELet (bindings, body, span) =>
              Ast.ELet
                ( List.map respanBinding bindings
                , respanExpr body
                , Diag.syntheticSpan span
                )
          | Ast.EArena (bindings, body, span) =>
              Ast.EArena
                ( List.map respanBinding bindings
                , respanExpr body
                , Diag.syntheticSpan span
                )
          | Ast.ERecord (fields, span) =>
              Ast.ERecord
                ( List.map
                    (fn (field, value) => (field, respanExpr value))
                    fields
                , Diag.syntheticSpan span
                )
          | Ast.ERecordUpdate (base, fields, span) =>
              Ast.ERecordUpdate
                ( respanExpr base
                , List.map
                    (fn (field, value) => (field, respanExpr value))
                    fields
                , Diag.syntheticSpan span
                )
          | Ast.EField (field, base, span) =>
              Ast.EField (field, respanExpr base, Diag.syntheticSpan span)
          | Ast.ETuple (values, span) =>
              Ast.ETuple (List.map respanExpr values, Diag.syntheticSpan span)
          | Ast.ETupleIndex (index, base, span) =>
              Ast.ETupleIndex (index, respanExpr base, Diag.syntheticSpan span)
          | Ast.ECase (scrutinee, branches, span) =>
              Ast.ECase
                ( respanExpr scrutinee
                , List.map branch branches
                , Diag.syntheticSpan span
                )
          | Ast.ETry (inner, span) =>
              Ast.ETry (respanExpr inner, Diag.syntheticSpan span)
          | Ast.ETryElse (operand, (name, fallback), span) =>
              Ast.ETryElse
                (respanExpr operand, (name, respanExpr fallback), Diag.syntheticSpan span)
          | Ast.EBorrow (mutable, ampersand, operand, span) =>
              Ast.EBorrow
                (mutable, ampersand, respanExpr operand, Diag.syntheticSpan span)
          | Ast.EFn (params, result, body, span) =>
              Ast.EFn
                ( List.map respanParam params
                , result
                , respanExpr body
                , Diag.syntheticSpan span
                )
          | Ast.EClosure {lam, captures, once, span} =>
              Ast.EClosure
                { lam = lam
                , captures =
                    List.map
                      (fn (name, useSpan) =>
                        (name, Diag.syntheticSpan useSpan))
                      captures
                , once = once
                , span = Diag.syntheticSpan span
                }
          | Ast.EExtern {symbol, library, params, result, span} =>
              Ast.EExtern
                { symbol = symbol
                , library = library
                , params = List.map respanParam params
                , result = result
                , span = Diag.syntheticSpan span
                }
        end

      and respanPattern pattern =
        case pattern of
          Ast.PVar (name, span) => Ast.PVar (name, Diag.syntheticSpan span)
        | Ast.PWildcard span => Ast.PWildcard (Diag.syntheticSpan span)
        | Ast.PInt (value, span) => Ast.PInt (value, Diag.syntheticSpan span)
        | Ast.PBool (value, span) => Ast.PBool (value, Diag.syntheticSpan span)
        | Ast.PString (text, rest, span) =>
            Ast.PString
              ( text
              , Option.map respanPattern rest
              , Diag.syntheticSpan span
              )
        | Ast.PBytes (text, rest, span) =>
            Ast.PBytes
              ( text
              , Option.map respanPattern rest
              , Diag.syntheticSpan span
              )
        | Ast.PConstructor (name, argument, span) =>
            Ast.PConstructor
              ( name
              , Option.map respanPattern argument
              , Diag.syntheticSpan span
              )
        | Ast.PTuple (patterns, span) =>
            Ast.PTuple (List.map respanPattern patterns, Diag.syntheticSpan span)
        | Ast.PRecord (fields, span) =>
            Ast.PRecord
              ( List.map
                  (fn (field, subpattern) =>
                    (field, respanPattern subpattern))
                  fields
              , Diag.syntheticSpan span
              )
        | Ast.POr (patterns, span) =>
            Ast.POr (List.map respanPattern patterns, Diag.syntheticSpan span)

      and respanBinding binding =
        case binding of
          Ast.BVal {name, annot, value, span} =>
            Ast.BVal
              { name = name
              , annot = annot
              , value = respanExpr value
              , span = Diag.syntheticSpan span
              }
        | Ast.BPat {pattern, value, span} =>
            Ast.BPat
              { pattern = respanPattern pattern
              , value = respanExpr value
              , span = Diag.syntheticSpan span
              }
        | Ast.BFun {name, nameSpan, params, result, body, span} =>
            Ast.BFun
              { name = name
              , nameSpan = Diag.syntheticSpan nameSpan
              , params = List.map respanParam params
              , result = result
              , body = respanExpr body
              , span = Diag.syntheticSpan span
              }
        | Ast.BGuard _ => raise Fail "lambda_spec: desugared guard binding"

      fun resolveExpected depth ty =
        if depth > 8 then NONE
        else
          case ty of
            Ast.TyName name =>
              (case List.find (fn (candidate, _) => candidate = name)
                       (!recordFieldsByName) of
                 SOME (_, fields) => SOME (Ast.TyRecord fields)
               | NONE =>
                   (case List.find
                           (fn (candidate, params, _) =>
                              candidate = name andalso List.null params)
                           (!aliasesByName) of
                      SOME (_, _, body) => resolveExpected (depth + 1) body
                    | NONE => NONE))
          | Ast.TyRecord _ => SOME ty
          | Ast.TyTuple _ => SOME ty
          | Ast.TyConsume (bang, inner) =>
              (case resolveExpected (depth + 1) inner of
                 SOME resolved => SOME (Ast.TyConsume (bang, resolved))
               | NONE => SOME ty)
          | Ast.TyAtMostOnce inner =>
              (case resolveExpected (depth + 1) inner of
                 SOME resolved => SOME (Ast.TyAtMostOnce resolved)
               | NONE => SOME ty)
          | _ => SOME ty

      fun gradeOfExpected expected =
        case expected of
          NONE => NONE
        | SOME ty =>
            (case resolveExpected 0 ty of
               SOME (Ast.TyConsume (true, Ast.TyFun _)) => SOME true
             | SOME (Ast.TyAtMostOnce (Ast.TyFun _)) => SOME false
             | _ => NONE)

      fun expectedField (expected, field) =
        case expected of
          NONE => NONE
        | SOME ty =>
            (case resolveExpected 0 ty of
               SOME (Ast.TyRecord fields) =>
                 (case List.find
                         (fn (candidate, _) => candidate = field) fields of
                    SOME (_, fieldTy) => SOME fieldTy
                  | NONE => NONE)
             | _ => NONE)

      fun expectedElements expected =
        case expected of
          NONE => NONE
        | SOME ty =>
            (case resolveExpected 0 ty of
               SOME (Ast.TyTuple elements) => SOME elements
             | _ => NONE)

      fun dataArguments (expected, name, params) =
        case expected of
          NONE => NONE
        | SOME ty =>
            (case resolveExpected 0 ty of
               SOME (Ast.TyName candidate) =>
                 if candidate = name andalso List.null params then SOME []
                 else NONE
             | SOME (Ast.TyApp (candidate, argument)) =>
                 if candidate <> name then NONE
                 else if List.length params <= 1 then SOME [argument]
                 else
                   (case argument of
                      Ast.TyTuple arguments =>
                        if List.length arguments = List.length params
                        then SOME arguments
                        else NONE
                    | _ => NONE)
             | _ => NONE)

      fun substituteType (substitution : (string * Ast.ty) list, ty) =
        let
          fun param name =
            case List.find (fn (candidate, _) => candidate = name)
                   substitution of
              SOME (_, replacement) => SOME replacement
            | NONE => NONE
        in
          case ty of
            Ast.TyVar (name, _) =>
              (case param name of
                 SOME replacement => replacement
               | NONE => ty)
          | Ast.TyTuple elements =>
              Ast.TyTuple
                (List.map (fn item => substituteType (substitution, item))
                   elements)
          | Ast.TyRecord fields =>
              Ast.TyRecord
                (List.map
                   (fn (field, fieldTy) =>
                     (field, substituteType (substitution, fieldTy)))
                   fields)
          | Ast.TyBorrow (mutable, ampersand, inner, provenance) =>
              Ast.TyBorrow
                (mutable, ampersand,
                 substituteType (substitution, inner), provenance)
          | Ast.TyApp (name, argument) =>
              Ast.TyApp (name, substituteType (substitution, argument))
          | Ast.TyNatAdd (left, right) =>
              Ast.TyNatAdd
                (substituteType (substitution, left),
                 substituteType (substitution, right))
          | Ast.TyNatMul (factor, inner) =>
              Ast.TyNatMul (factor, substituteType (substitution, inner))
          | Ast.TyConsume (bang, inner) =>
              Ast.TyConsume (bang, substituteType (substitution, inner))
          | Ast.TyAtMostOnce inner =>
              Ast.TyAtMostOnce (substituteType (substitution, inner))
          | Ast.TyFun (params, result) =>
              Ast.TyFun
                ( List.map (fn item => substituteType (substitution, item))
                    params
                , substituteType (substitution, result) )
          | _ => ty
        end

      fun constructorArgumentType (expected, dataName, params, argumentTy) =
        case (argumentTy, dataArguments (expected, dataName, params)) of
          (SOME declared, SOME arguments) =>
            if List.length arguments = List.length params then
              SOME
                (substituteType
                   (ListPair.zip
                      (List.map
                         (fn Ast.TypeParam (name, _) => name
                           | Ast.NatParam name => "#" ^ name)
                         params,
                       arguments),
                    declared))
            else SOME declared
        | _ => argumentTy

      fun capturesOf lam =
        case List.find (fn (candidate, _) => candidate = lam) (!lambdaCaptures) of
          SOME (_, captures) => captures
        | NONE => []

      fun walk (rewrite : rewrite option, bound : string list, expression) =
        case expression of
          Ast.EExt _ => raise Fail "lambda_spec: unexpanded extension"
        | Ast.EInt _ => expression
        | Ast.ENat _ => expression
        | Ast.EFloat _ => expression
        | Ast.EString _ => expression
        | Ast.EInterp (parts, span) =>
            Ast.EInterp
              ( List.map
                  (fn item =>
                    case item of
                      Ast.IText text => Ast.IText text
                    | Ast.IExpr inner => Ast.IExpr (walk (rewrite, bound, inner)))
                  parts
              , span
              )
        | Ast.EBool _ => expression
        | Ast.EUnit _ => expression
        | Ast.EVar (name, span) =>
            (case rewrite of
               SOME {param, ...} =>
                 if name = param andalso not (isIn name bound) then
                   raise SpecializationError
                     ( "callback `" ^ param ^ "` is stored or returned"
                     , [ "the function does not call the callback directly"
                       , "a capturing lambda cannot become a function value" ]
                     )
                 else expression
             | NONE => expression)
        | Ast.ECall (name, arguments, span) =>
            if name = "$yack.thread.spawn" andalso
               List.length arguments = 1
            then

              let
                val bodyType =
                  case findFunction name of
                    SOME parts =>
                      (case #params parts of
                         param :: _ => #annot param
                       | [] => NONE)
                  | NONE => NONE
              in
                Ast.ECall
                  ( name
                  , [ walkExpected (rewrite, bound, bodyType, hd arguments) ]
                  , span )
              end
            else
            let
              val savedGenerated = !generated
              val savedDiagnostics = !diagnostics
              val savedMemo = !memo
              val savedLambdas = !lambdaMemo
              val savedNames = !specializedNames
              fun fallback () = Ast.ECall (name, arguments, span)
            in
              ( let

                  fun walkArg argument =
                    case (rewrite, argument) of
                      (SOME info, Ast.EVar (candidate, _)) =>
                        if candidate = #param info andalso
                           not (isIn (#param info) bound)
                        then argument
                        else walk (rewrite, bound, argument)
                    | _ => walk (rewrite, bound, argument)
                  val arguments' = List.map walkArg arguments
                  val direct =
                    case rewrite of
                      SOME {param, lam, captures} =>
                        if name = param andalso not (isIn name bound) then
                          SOME
                            ( Ast.ECall
                                ( lam
                                , arguments' @ captureArgs (span, captures)
                                , span
                                )
                            )
                        else NONE
                    | NONE => NONE
                in
                  case direct of
                    SOME result => result
                  | NONE =>
                      let
                        val forwardedIndices =
                          case rewrite of
                            SOME info =>
                              List.filter
                                (fn position =>
                                  case List.nth (arguments', position) of
                                    Ast.EVar (candidate, _) =>
                                      candidate = #param info andalso
                                      not (isIn (#param info) bound)
                                  | _ => false)
                                (List.tabulate
                                   (List.length arguments', fn i => i))
                            | NONE => []
                        val _ =
                          if List.length forwardedIndices > 1 then
                            raise SpecializationError
                              ( "callback is forwarded more than once in one call"
                              , [ "pass the captured values explicitly instead" ]
                              )
                          else ()
                        val known =
                          case forwardedIndices of
                            index :: _ => SOME index
                          | [] => NONE
                      in
                        case known of
                          SOME index =>
                            specializedCall
                              (name, arguments', span, bound,
                               Known (valOf rewrite, index), fallback)
                        | NONE =>
                            let
                              val freshIndex =
                                findIndex
                                  (fn argument =>
                                    case argument of
                                      Ast.EFn (params, _, body, _) =>
                                        not (null
                                               (LocalFun.freeVariables
                                                  (bound, List.map (fn param => #name param) params, body)))
                                    | _ => false)
                                  arguments'
                            in
                              case freshIndex of
                                SOME index =>
                                  specializedCall
                                    (name, arguments', span, bound,
                                     Fresh index, fallback)
                                | NONE => Ast.ECall (name, arguments', span)
                            end
                      end
                end )
              handle SpecializationError (message, notes) =>
                ( generated := savedGenerated
                ; diagnostics := savedDiagnostics
                ; memo := savedMemo
                ; lambdaMemo := savedLambdas
                ; specializedNames := savedNames
                ; report
                    "E0511"
                    ("cannot pass a capturing lambda to `" ^
                     Diag.displayName name ^ "`: " ^ message)
                    span
                    (notes @
                     [ "`" ^ Diag.displayName name ^
                       "` cannot specialize a capturing callback" ])
                    [ "pass the captured values as explicit arguments"
                    , "or declare the callback at module level"
                    ]
                ; fallback ()
                )
            end
        | Ast.EBin (operator, left, right, span) =>
            Ast.EBin
              ( operator
              , walk (rewrite, bound, left)
              , walk (rewrite, bound, right)
              , span
              )
        | Ast.ENeg (operand, span) =>
            Ast.ENeg (walk (rewrite, bound, operand), span)
        | Ast.EIf (condition, thenBranch, elseBranch, span) =>
            Ast.EIf
              ( walk (rewrite, bound, condition)
              , walk (rewrite, bound, thenBranch)
              , walk (rewrite, bound, elseBranch)
              , span
              )
        | Ast.ELet (bindings, body, span) =>
            let
              val (bindings', bound') = walkBindings (rewrite, bound, bindings)
            in
              Ast.ELet (bindings', walk (rewrite, bound', body), span)
            end
        | Ast.EArena (bindings, body, span) =>
            let
              val (bindings', bound') = walkBindings (rewrite, bound, bindings)
            in
              Ast.EArena (bindings', walk (rewrite, bound', body), span)
            end
        | Ast.ERecord (fields, span) =>
            Ast.ERecord
              ( List.map
                  (fn (field, value) => (field, walk (rewrite, bound, value)))
                  fields
              , span
              )
        | Ast.ERecordUpdate (base, fields, span) =>
            Ast.ERecordUpdate
              ( walk (rewrite, bound, base)
              , List.map
                  (fn (field, value) => (field, walk (rewrite, bound, value)))
                  fields
              , span
              )
        | Ast.EField (field, base, span) =>
            Ast.EField (field, walk (rewrite, bound, base), span)
        | Ast.ETuple (values, span) =>
            Ast.ETuple (List.map (fn value => walk (rewrite, bound, value)) values, span)
        | Ast.ETupleIndex (index, base, span) =>
            Ast.ETupleIndex (index, walk (rewrite, bound, base), span)
        | Ast.ECase (scrutinee, branches, span) =>
            Ast.ECase
              ( walk (rewrite, bound, scrutinee)
              , List.map
                  (fn (pattern, guard, body) =>
                    let
                      val bound' = LocalFun.patternNames pattern @ bound
                    in
                      ( pattern
                      , Option.map (fn condition => walk (rewrite, bound', condition)) guard
                      , walk (rewrite, bound', body)
                      )
                    end)
                  branches
              , span
              )
        | Ast.ETry (inner, span) =>
            Ast.ETry (walk (rewrite, bound, inner), span)
        | Ast.ETryElse (operand, (name, fallback), span) =>
            Ast.ETryElse
              ( walk (rewrite, bound, operand)
              , (name, walk (rewrite, bound, fallback))
              , span
              )
        | Ast.EBorrow (mutable, ampersand, operand, span) =>
            Ast.EBorrow
              (mutable, ampersand, walk (rewrite, bound, operand), span)
        | Ast.EFn (params, result, body, span) =>
            Ast.EFn
              ( params
              , result
              , walkExpected
                  ( rewrite
                  , List.map (fn param => #name param) params @ bound
                  , result
                  , body )
              , span
              )
        | Ast.EClosure _ => expression
        | Ast.EExtern _ => expression

      and walkExpected (rewrite, bound, expected, expression) =
        case expression of
          Ast.EFn (params, result, body, span) =>
            (case gradeOfExpected expected of
               SOME once =>
                 let
                   val captures =
                     LocalFun.freeVariables
                       ( bound
                       , List.map (fn param => #name param) params
                       , body )
                 in
                   if List.null captures then

                     walk (rewrite, bound, expression)
                   else
                     let
                       val lam =
                         liftLambda
                           (params, result, body, span, captures, bound)
                     in
                       Ast.EClosure
                         { lam = lam
                         , captures = capturesOf lam
                         , once = once
                         , span = span
                         }
                     end
                 end
             | NONE => walk (rewrite, bound, expression))
        | Ast.ERecord (fields, span) =>
            Ast.ERecord
              ( List.map
                  (fn (field, value) =>
                    ( field
                    , walkExpected
                        (rewrite, bound, expectedField (expected, field),
                         value)
                    ))
                  fields
              , span )
        | Ast.ETuple (values, span) =>
            (case expectedElements expected of
               SOME elements =>
                 if List.length elements = List.length values then
                   Ast.ETuple
                     ( ListPair.map
                         (fn (value, elementTy) =>
                           walkExpected
                             (rewrite, bound, SOME elementTy, value))
                         (values, elements)
                     , span )
                 else
                   Ast.ETuple
                     ( List.map
                         (fn value =>
                           walkExpected (rewrite, bound, NONE, value))
                         values
                     , span )
             | NONE =>
                 Ast.ETuple
                   ( List.map
                       (fn value => walkExpected (rewrite, bound, NONE, value))
                       values
                   , span ))
        | Ast.EIf (condition, thenBranch, elseBranch, span) =>
            Ast.EIf
              ( walk (rewrite, bound, condition)
              , walkExpected (rewrite, bound, expected, thenBranch)
              , walkExpected (rewrite, bound, expected, elseBranch)
              , span )
        | Ast.ELet (bindings, body, span) =>
            let
              val (bindings', bound') =
                walkBindings (rewrite, bound, bindings)
            in
              Ast.ELet
                (bindings', walkExpected (rewrite, bound', expected, body),
                 span)
            end
        | Ast.EArena (bindings, body, span) =>
            let
              val (bindings', bound') =
                walkBindings (rewrite, bound, bindings)
            in
              Ast.EArena
                (bindings', walkExpected (rewrite, bound', expected, body),
                 span)
            end
        | Ast.ECase (scrutinee, branches, span) =>
            Ast.ECase
              ( walk (rewrite, bound, scrutinee)
              , List.map
                  (fn (pattern, guard, body) =>
                    let
                      val bound' = LocalFun.patternNames pattern @ bound
                    in
                      ( pattern
                      , Option.map
                          (fn condition =>
                             walk (rewrite, bound', condition))
                          guard
                      , walkExpected (rewrite, bound', expected, body) )
                    end)
                  branches
              , span )
        | Ast.ECall (name, [argument], span) =>
            (case List.find
                    (fn (candidate, _, _, _) => candidate = name)
                    (!constructorsByName) of
               SOME (_, dataName, params, argumentTy) =>
                 let
                   val expectedArgument =
                     constructorArgumentType
                       (expected, dataName, params, argumentTy)
                 in
                   Ast.ECall
                     ( name
                     , [ walkExpected (rewrite, bound, expectedArgument,
                                       argument)
                       ]
                     , span )
                 end
             | NONE => walk (rewrite, bound, expression))
        | Ast.ECall _ => walk (rewrite, bound, expression)
        | _ => walk (rewrite, bound, expression)

      and walkBindings (rewrite, bound, bindings) =
        let
          fun loop (bound, kept, []) = (List.rev kept, bound)
            | loop (bound, kept, binding :: rest) =
                (case binding of
                   Ast.BVal {name, annot, value, span} =>
                     let

                       val value' =
                         walkExpected (rewrite, bound, annot, value)
                     in
                       loop
                         ( name :: bound
                         , Ast.BVal
                             { name = name
                             , annot = annot
                             , value = value'
                             , span = span
                             } :: kept
                         , rest
                         )
                     end
                 | Ast.BPat {pattern, value, span} =>
                     loop
                       ( LocalFun.patternNames pattern @ bound
                       , Ast.BPat
                           { pattern = pattern
                           , value = walk (rewrite, bound, value)
                           , span = span
                           } :: kept
                       , rest
                       )
                 | Ast.BFun {name, nameSpan, params, result, body, span} =>
                     let
                       val names = List.map (fn param => #name param) params
                       val body' =
                         walkExpected
                           (rewrite, name :: names @ bound, result, body)
                     in
                       loop
                         ( name :: bound
                         , Ast.BFun
                             { name = name
                             , nameSpan = nameSpan
                             , params = params
                             , result = result
                             , body = body'
                             , span = span
                             } :: kept
                         , rest
                         )
                     end
                 | Ast.BGuard _ => raise Fail "lambda_spec: desugared guard binding")
        in
          loop (bound, [], bindings)
        end

      and specializedCall (callee, arguments, span, bound, kind, fallback) =
        let
          val (index, lam, captures) =
            case kind of
              Known (info, index) => (index, #lam info, #captures info)
            | Fresh index =>
                (case List.nth (arguments, index) of
                   Ast.EFn (params, result, body, lambdaSpan) =>
                     let
                       val captures = LocalFun.freeVariables (bound, List.map (fn param => #name param) params, body)
                       val name =
                         liftLambda (params, result, body, lambdaSpan, captures, bound)
                     in
                       (index, name, captures)
                     end
                 | _ => raise Fail "lambda_spec: non-lambda specialization argument")
          val specialized = getSpecialization (callee, index, lam, captures)
        in
          Ast.ECall
            ( specialized
            , dropIndex (arguments, index) @ captureArgs (span, captures)
            , span
            )
        end

      and liftLambda (params, result, body, span, captures, bound) =
        case List.find (fn (origin, _) => origin = span) (!lambdaMemo) of
          SOME (_, name) => name
        | NONE =>
        let
          val name = fresh "$lam"
          val _ = lambdaMemo := (span, name) :: !lambdaMemo
          val capturePositions =
            LocalFun.freeVariableSpans
              (bound, List.map (fn param => #name param) params, body)
          val _ = lambdaCaptures := (name, capturePositions) :: !lambdaCaptures
          val capturedParams =
            List.map
              (fn (capture, origin) =>
                { name = capture
                , annot = annotationOf capture
                , span = Diag.syntheticSpan origin
                })
              capturePositions
          val declaration =
            Ast.DFun
              { name = name
              , nameSpan = Diag.syntheticSpan span
              , params = List.map respanParam (params @ capturedParams)
              , result = result
              , recursive = false
              , body = respanExpr body
              , span = Diag.syntheticSpan span
              , attributes = []
              }
          val _ = generated := declaration :: !generated
        in
          name
        end

      and getSpecialization (callee, index, lam, captures) =
        case List.find
               (fn (name, position, lambda, _) =>
                 name = callee andalso position = index andalso lambda = lam)
               (!memo) of
          SOME (_, _, _, name) => name
        | NONE =>
            (case findFunction callee of
               NONE =>
                 raise SpecializationError
                   ( "`" ^ Diag.displayName callee ^
                     "` is not a Yack function with a body"
                   , [ "builtins, externs and function values cannot specialize a callback"
                     , "write a Yack function that calls the callback directly" ]
                   )
             | SOME parts =>
                 let
                   val parameters = #params parts
                 in
                   if index < 0 orelse index >= List.length parameters then
                     raise SpecializationError
                       ("invalid callback argument index", [])
                   else if List.length
                             (List.filter
                                (fn (_, _, lambda, _) => lambda = lam)
                                (!memo)) >= 64 then
                     raise SpecializationError
                       ( "specialization limit: more than 64 clones for one lambda"
                       , [ "the callback is forwarded through too many functions" ]
                       )
                   else
                     let
                       val name =
                         fresh ("$spec." ^ Diag.displayName callee ^ "." ^
                                Int.toString index)
                       val _ =
                         memo := (callee, index, lam, name) :: !memo
                       val _ =
                         if isIn callee (!specializedNames) then ()
                         else specializedNames := callee :: !specializedNames
                       val callback = #name (List.nth (parameters, index))
                       val callbackType =
                         case #annot (List.nth (parameters, index)) of
                           SOME ty => Ast.tyToString ty
                         | NONE => ""

                       val calleeNames =
                         List.map (fn param => #name param) parameters
                       val captureNames =
                         List.map
                           (fn capture =>
                              if isIn capture calleeNames
                              then fresh ("$cap." ^ capture)
                              else capture)
                           captures
                       val newParams =
                         dropIndex (parameters, index) @
                         captureParams (#span parts, captureNames)

                       val finalParams = List.map respanParam newParams
                       val captureUses =
                         case List.find
                                (fn (candidate, _) => candidate = lam)
                                (!lambdaCaptures) of
                           SOME (_, uses) => uses
                         | NONE => []

                       val captureOffset =
                         List.length finalParams - List.length captures
                       val () =
                         List.app
                           (fn (position, capture) =>
                             case List.find
                                    (fn (candidate, _) => candidate = capture)
                                    captureUses of
                               NONE => ()
                             | SOME (_, useSpan) =>
                                 CaptureOrigins.add
                                   ( #span
                                       (List.nth
                                          (finalParams, captureOffset + position))
                                   , { capture = capture
                                     , useSpan = useSpan
                                     , callee = Diag.displayName callee
                                     , param = callback
                                     , paramType = callbackType
                                     }
                                   ))
                           (ListPair.zip
                              (List.tabulate (List.length captures,
                                              fn position => position),
                               captures))
                       val body =
                         walk
                           ( SOME
                               { param = callback
                               , lam = lam
                               , captures = captureNames
                               }
                           , List.map (fn param => #name param) newParams
                           , #body parts
                           )
                       val declaration =
                         Ast.DFun
                           { name = name
                           , nameSpan = Diag.syntheticSpan (#nameSpan parts)
                           , params = finalParams
                           , result = #result parts
                           , recursive = #recursive parts
                           , body = respanExpr body
                           , span = Diag.syntheticSpan (#span parts)
                           , attributes = []
                           }
                       val _ = generated := declaration :: !generated
                     in
                       name
                     end
                 end)

      fun transformDeclaration declaration =
        case declaration of
          Ast.DFun {name, nameSpan, params, result, recursive, body, span,
                    attributes} =>
            let
              val savedAnnotations = !captureAnnotations
              val _ =
                captureAnnotations :=
                  List.map (fn param => (#name param, #annot param)) params

              val body' =
                walkExpected
                  (NONE, List.map (fn param => #name param) params, result,
                   body)
              val _ = captureAnnotations := savedAnnotations
            in
              Ast.DFun
                { name = name
                , nameSpan = nameSpan
                , params = params
                , result = result
                , recursive = recursive
                , body = body'
                , span = span
                , attributes = attributes
                }
            end
        | _ => declaration

      val program' = List.map transformDeclaration program
    in
      { program = program' @ List.rev (!generated)
      , diagnostics = List.rev (!diagnostics)
      , sources = List.rev (!specializedNames)
      }
    end
end
