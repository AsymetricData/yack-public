structure LowerCtx =
struct

  type substitution = (int * Types.ty) list

  type valueSubstitution = (int * string) list

  type queued = string * substitution * valueSubstitution

  type 'a spanTable = (Diag.span * 'a) SpanTable.table

  type lowerExprFn = substitution -> Ast.expr -> Ir.expr

  type input =
    { program : Ast.program
    , functions : (string * Check.funSig) list
    , datatypes : Check.declaredData list
    , expressionTypes : (Diag.span * Types.ty) list
    , bindingTypes : (Diag.span * Types.ty) list
    , calls : Check.callInfo list
    , functionValues : Check.functionValue list
    , applications : (Diag.span * Types.ty) list
    , drops : Diag.span list
    , partialDrops : (Diag.span * int list list) list
    , earlyDrops : (Diag.span * Ownership.earlyDrop list) list
    , borrowedLambdaParams : (Diag.span * string) list
    , mode : Memory.mode
    }

  type traceSite =
    { id : int
    , span : Diag.span
    , function : string
    , line : int
    , column : int
    , kind : string
    , scope : string
    , allocates : bool
    , siteRef : Ir.site ref option
    , inArena : bool
    , inline : bool
    , destination : string
    , reason : string
    }

  type t =
    { mode : Memory.mode
    , stackMode : bool
    , context : Types.context
    , diagnostics : Diag.t list ref
    , emitted : Ir.funDef list ref
    , dataDefinitions : Ir.dataDef list ref
    , dataSeen : StringSet.t
    , queue : queued list ref
    , seen : StringSet.t
    , reported : StringSet.t
    , currentFunEnv : (string * string) list ref

    , currentBorrowed : string list ref
    , currentFunctionName : string ref
    , traceCounter : int ref
    , traceSites : traceSite list ref
    , externDeclarations : Ir.externDecl list ref
    , arenaDepth : int ref
    , tempCounter : int ref
    , lambdaCounter : int ref
    , expressionTypeTable : Types.ty spanTable
    , bindingTypeTable : Types.ty spanTable
    , callTable : Check.callInfo spanTable
    , functionValueTable : Check.functionValue spanTable
    , applicationTable : Types.ty spanTable
    , dropTable : unit spanTable
    , partialDropTable : int list list spanTable
    , program : Ast.program
    , functions : (string * Check.funSig) list
    , datatypes : Check.declaredData list
    , earlyDrops : (Diag.span * Ownership.earlyDrop list) list
    , borrowedLambdaParams : (Diag.span * string) list
    , lowerExprRef : lowerExprFn option ref
    }

  fun make
      ({ program
       , functions
       , datatypes
       , expressionTypes
       , bindingTypes
       , calls
       , functionValues
       , applications
       , drops
       , partialDrops
       , earlyDrops
       , borrowedLambdaParams
       , mode
       , ...
       } : input) : t =
    let
      val stackMode = (mode = Memory.Stack)
      val context = Types.newContext ()
      val diagnostics = ref []
      val emitted = ref []
      val _ = InlineData.reset ()
      val dataDefinitions = ref []
      val dataSeen = StringSet.create 64
      val queue = ref []
      val seen = StringSet.create 128
      val reported = StringSet.create 128
      val currentFunEnv : (string * string) list ref = ref []
      val currentBorrowed : string list ref = ref []
      val currentFunctionName = ref ""
      val traceCounter = ref 0
      val traceSites = ref []
      val externDeclarations = ref []
      val arenaDepth = ref 0
      val tempCounter = ref 0
      val lambdaCounter = ref 0
      val expressionTypeTable = SpanTable.make expressionTypes
      val bindingTypeTable = SpanTable.make bindingTypes
      val callTable =
        SpanTable.make (List.map (fn call => (#span call, call)) calls)
      val functionValueTable =
        SpanTable.make
          (List.map (fn value => (#span value, value)) functionValues)
      val applicationTable = SpanTable.make applications
      val dropTable =
        SpanTable.make (List.map (fn span => (span, ())) drops)
      val partialDropTable = SpanTable.make partialDrops
    in
      { mode = mode
      , stackMode = stackMode
      , context = context
      , diagnostics = diagnostics
      , emitted = emitted
      , dataDefinitions = dataDefinitions
      , dataSeen = dataSeen
      , queue = queue
      , seen = seen
      , reported = reported
      , currentFunEnv = currentFunEnv
      , currentBorrowed = currentBorrowed
      , currentFunctionName = currentFunctionName
      , traceCounter = traceCounter
      , traceSites = traceSites
      , externDeclarations = externDeclarations
      , arenaDepth = arenaDepth
      , tempCounter = tempCounter
      , lambdaCounter = lambdaCounter
      , expressionTypeTable = expressionTypeTable
      , bindingTypeTable = bindingTypeTable
      , callTable = callTable
      , functionValueTable = functionValueTable
      , applicationTable = applicationTable
      , dropTable = dropTable
      , partialDropTable = partialDropTable
      , program = program
      , functions = functions
      , datatypes = datatypes
      , earlyDrops = earlyDrops
      , borrowedLambdaParams = borrowedLambdaParams
      , lowerExprRef = ref NONE
      }
    end

  fun lowerExpr (cx : t) substitution expression =
    case !(#lowerExprRef cx) of
      SOME lower => lower substitution expression
    | NONE => raise Fail "LowerCtx.lowerExpr: not set"
end
