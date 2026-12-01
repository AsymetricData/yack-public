structure DriverTypes =
struct
  type sourceEntry =
    { id : int
    , path : string
    , map : Source.t
    }

  val diagnosticStyle : Diag.style ref = ref Diag.plain

  type nativeLibrary =
    { package : string
    , manifest : string
    , root : string
    , name : string
    , pkgConfig : string option
    , libs : string list
    , sources : string list
    , includeDirs : string list
    , cflags : string list
    , ldflags : string list
    , error : (string * string) option
    }

  type checked =
    { source : string
    , sources : sourceEntry list
    , natives : nativeLibrary list

    , dependencyAliases : string list
    , entryPackage : string
    , program : Ast.program
    , resolution : Resolve.result
    , functions : (string * Check.funSig) list
    , bindingTypes : (Diag.span * Types.ty) list
    , expressionTypes : (Diag.span * Types.ty) list
    , calls : Check.callInfo list
    , functionValues : Check.functionValue list
    , applications : (Diag.span * Types.ty) list
    , drops : Diag.span list
    , partialDrops : (Diag.span * int list list) list
    , earlyDrops : (Diag.span * Ownership.earlyDrop list) list
    , borrowedLambdaParams : (Diag.span * string) list
    , types : Check.declaredType list
    , aliases : Check.declaredAlias list
    , datatypes : Check.declaredData list
    }

  type loadOptions =
    { read : string -> string option
    , requireMain : bool
    , memory : Memory.mode

    , tolerant : bool

    , extTimeoutMs : int
    , report : sourceEntry list * Diag.t list -> unit
    , note : string -> unit
    }
end
