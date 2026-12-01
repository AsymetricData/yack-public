structure LlvmCtx =
struct
  open LlvmTypes

  type lowerExprFn = localEntry list -> Ir.expr -> value

  type input =
    { mode : Memory.mode
    , program : Ir.program
    }

  type t =
    { mode : Memory.mode
    , stackMode : bool
    , stackPlan : StackPlan.plan
    , datatypes : Ir.dataDef list

    , lines : string list ref
    , counter : int ref

    , fnClosures : (string * Ir.ty) list ref

    , dynAdapters : (string * string * Ir.ty) list ref

    , threadValueEntries : (string * string * Ir.ty) list ref

    , dynFreeAdapters : string list ref

    , dynOnceDropNeeded : bool ref
    , dynAtMostDropNeeded : bool ref

    , functionParams : (string * Ir.ty list) list

    , capturingClosures : (string * Ir.ty * Ir.ty list * int) list ref
    , stringLiterals : (string * string) list ref
    , stringCounter : int ref

    , calledSymbols : string list ref

    , currentRegionArg : string ref
    , currentDestArg : string ref
    , reuseTokens : (string * value) list ref
    , storeRoot : bool ref
    , arenaDirty : (value * Ir.ty) list ref list ref
    , selfLoop : (value list -> unit) option ref
    , currentFunctionName : string ref
    , currentIsRecursive : bool ref
    , currentNeedsRegion : bool ref
    , inPromotion : bool ref

    , promotionRegion : string ref
    , inEntryBlock : bool ref
    , hasDynamicAlloca : bool ref

    , entryAllocas : string list ref
    , addressTaken : StringSet.t ref
    , arenaMarks : (string * string * string) list ref
    , lowerExprRef : lowerExprFn option ref
    }

  fun make ({ mode, program } : input) : t =
    let
      val functions = #functions program
      val datatypes = #datatypes program
      val lines = ref []
      val counter = ref 0
      val fnClosures = ref ([] : (string * Ir.ty) list)
      val dynAdapters = ref ([] : (string * string * Ir.ty) list)
      val threadValueEntries = ref ([] : (string * string * Ir.ty) list)
      val dynFreeAdapters = ref ([] : string list)
      val dynOnceDropNeeded = ref false
      val dynAtMostDropNeeded = ref false
      val capturingClosures =
        ref ([] : (string * Ir.ty * Ir.ty list * int) list)
      val functionParams =
        List.map
          (fn (definition : Ir.funDef) =>
            (#name definition, List.map #2 (#params definition)))
          functions
      val stringLiterals = ref []
      val stringCounter = ref 0
      val calledSymbols = ref ([] : string list)
      val stackMode = (mode = Memory.Stack)
      val stackPlan = StackPlan.analyze functions
      val currentRegionArg = ref "%region"
      val currentDestArg = ref "%dest"

      val reuseTokens : (string * value) list ref = ref []
      val storeRoot = ref false
      val arenaDirty = ref ([] : (value * Ir.ty) list ref list)

      val selfLoop = ref (NONE : (value list -> unit) option)
      val currentFunctionName = ref ""
      val currentIsRecursive = ref false
      val currentNeedsRegion = ref true
      val inPromotion = ref false
      val promotionRegion = ref "%region"

      val inEntryBlock = ref false
      val hasDynamicAlloca = ref false
      val entryAllocas = ref ([] : string list)

      val addressTaken = ref (StringSet.create 16)

      val arenaMarks = ref ([] : (string * string * string) list)
    in
      { mode = mode
      , stackMode = stackMode
      , stackPlan = stackPlan
      , datatypes = datatypes
      , lines = lines
      , counter = counter
      , fnClosures = fnClosures
      , dynAdapters = dynAdapters
      , threadValueEntries = threadValueEntries
      , dynFreeAdapters = dynFreeAdapters
      , dynOnceDropNeeded = dynOnceDropNeeded
      , dynAtMostDropNeeded = dynAtMostDropNeeded
      , functionParams = functionParams
      , capturingClosures = capturingClosures
      , stringLiterals = stringLiterals
      , stringCounter = stringCounter
      , calledSymbols = calledSymbols
      , currentRegionArg = currentRegionArg
      , currentDestArg = currentDestArg
      , reuseTokens = reuseTokens
      , storeRoot = storeRoot
      , arenaDirty = arenaDirty
      , selfLoop = selfLoop
      , currentFunctionName = currentFunctionName
      , currentIsRecursive = currentIsRecursive
      , currentNeedsRegion = currentNeedsRegion
      , inPromotion = inPromotion
      , promotionRegion = promotionRegion
      , inEntryBlock = inEntryBlock
      , hasDynamicAlloca = hasDynamicAlloca
      , entryAllocas = entryAllocas
      , addressTaken = addressTaken
      , arenaMarks = arenaMarks
      , lowerExprRef = ref NONE
      }
    end

  fun lowerExpr (cx : t) (locals : localEntry list) (expression : Ir.expr) :
      value =
    case !(#lowerExprRef cx) of
      SOME lower => lower locals expression
    | NONE => raise Fail "LlvmCtx.lowerExpr: not set"
end
