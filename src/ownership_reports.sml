structure OwnershipReports =
struct
  open OwnershipTypes

  type env =
    { report : string -> string -> Diag.span -> string list -> string list -> unit
    , bindingById : int -> Resolve.binding option
    , bindingTypeById : int -> Types.ty option
    , bindings : Resolve.binding list
    , isOnceBinding : int -> bool
    }

  fun make (env : env) =
    let
      val report = #report env
      val bindingById = #bindingById env
      val bindingTypeById = #bindingTypeById env
      val bindings = #bindings env
      val isOnceBinding = #isOnceBinding env

      fun bindingName id =
  case bindingById id of
    SOME binding => #name binding
  | NONE => "?"

      fun placeDescription expression =
  case expression of
    Ast.EVar (name, _) => name
  | Ast.EField (field, base, _) =>
      placeDescription base ^ "." ^ field
  | Ast.ETupleIndex (index, base, _) =>
      placeDescription base ^ "." ^ Int.toString index
  | _ => "?"

      fun isConstructor name =
  List.exists
    (fn binding =>
      #name binding = name andalso #kind binding = Resolve.Constructor)
    bindings

      fun reportUseAfterMove id span =
  report
    "E0402"
    ("value `" ^ bindingName id ^ "` is used after being moved")
    span
    ["the value was already transferred to another owner"]
    ["move the use before the transfer, or copy the value if its type is Copy"]

      fun linearConsumeHint id =
  case bindingTypeById id of
    SOME ty =>
      if Types.isOnceFn ty then
        "call `" ^ bindingName id ^ "` exactly once on every path"
      else
        (case Types.prune ty of
           Types.TToken =>
             "consume it with `consume_token (" ^ bindingName id ^ ")`"
         | Types.TResource =>
             "release it with `drop_resource (" ^ bindingName id ^ ")`"
         | _ =>
             "pass `" ^ bindingName id ^
             "` to a function that takes ownership, or return it")
  | NONE => "pass it to a function that takes ownership, or return it"

      fun reportPlaceUseAfterMove (expression, id, span) =
  let
    val description = placeDescription expression
  in
    if description = bindingName id then reportUseAfterMove id span
    else
      report
        "E0402"
        ("value `" ^ description ^ "` is used after being moved")
        span
        [ "`" ^ description ^
          "` no longer owns this value: it was moved out earlier"
        , "the owner `" ^ bindingName id ^
          "` still exists, but this place is uninitialized"
        ]
        [ "move this use before the transfer"
        , "or use another field of `" ^ bindingName id ^ "`"
        ]
  end

      fun gradeLabel ExactlyOnce = "callable-once"
        | gradeLabel AtMostOnce = "at-most-once"

      fun gradeSyntax ExactlyOnce = "!(...)"
        | gradeSyntax AtMostOnce = "@(...)"

      fun gradeRule ExactlyOnce = "must be called exactly once on every path"
        | gradeRule AtMostOnce = "may be called at most once on every path"

      fun reportCalledMoreThanOnce grade id span =
  report
    "E0402"
    (gradeLabel grade ^ " function `" ^ bindingName id ^
     "` is called more than once")
    span
    [ "a `" ^ gradeSyntax grade ^ "` function " ^ gradeRule grade
    , "the second call would run the function body twice"
    ]
    [ "call it once and reuse the result"
    , "or declare the parameter as a plain `A -> B` if it must be called several times"
    ]

      fun reportCallLimitedStored grade id span =
  report
    "E0520"
    (gradeLabel grade ^ " function `" ^ bindingName id ^
     "` can only be called or passed to a " ^
     (case grade of
        ExactlyOnce => "`!(...)` parameter"
      | AtMostOnce => "`!(...)` or `@(...)` parameter"))
    span
    [ "`" ^ gradeSyntax grade ^ "` functions are " ^
      (case grade of
         ExactlyOnce => "called exactly once"
       | AtMostOnce => "called at most once") ^
      ": storing, copying or returning one would lose that guarantee" ]
    [ "call it here, or declare the receiving parameter as " ^
      (case grade of
         ExactlyOnce => "`!(...)`"
       | AtMostOnce => "`@(...)` or `!(...)`") ]

      fun reportOnceToAtMost id span =
  report
    "E0521"
    ("callable-once function `" ^ bindingName id ^
     "` cannot be passed to `@(...)`: the callee may never call it, but `" ^
     bindingName id ^ "` must be called exactly once")
    span
    [ "a `@(...)` parameter may be called zero times"
    , "a `!(...)` function must be called exactly once"
    ]
    [ "call it here, or pass it to a `!(...)` parameter" ]

      fun reportOnceNeverCalled id =
  case bindingById id of
    NONE => ()
  | SOME binding =>
      report
        "E0403"
        ("callable-once function `" ^ #name binding ^
         "` is never called on this path")
        (#span binding)
        [ "a `!(...)` function must be called exactly once on every path"
        , "leaving it uncalled is rejected instead of dropping the function"
        ]
        [ "call `" ^ #name binding ^ "` exactly once on every path"
        , "or move the call after the `if`/`case` so every branch reaches it"
        ]

      fun reportCapture (origin : CaptureOrigins.origin) =
  let
    val {code, message, notes, hints} = CaptureOrigins.diagnostic origin
  in
    report code message (#useSpan origin) notes hints
  end

      fun reportNotConsumed id =
  if isOnceBinding id then reportOnceNeverCalled id
  else
  case bindingById id of
    NONE => ()
  | SOME binding =>
      (case CaptureOrigins.find (#span binding) of
         SOME origin => reportCapture origin
       | NONE =>
           report
             "E0403"
             ("linear value `" ^ #name binding ^
              "` is never consumed on this path")
             (#span binding)
             [ "values with the Linear property must be consumed exactly once on every path"
             , "leaving it alive is rejected instead of freeing it implicitly"
             ]
             [ linearConsumeHint id
             , "or move the consumption after the `if`/`case` so every branch reaches it"
             ])

      fun reportBranchMismatch id =
  if isOnceBinding id then reportOnceNeverCalled id
  else
  case bindingById id of
    NONE => ()
  | SOME binding =>
      (case CaptureOrigins.find (#span binding) of
         SOME origin => reportCapture origin
       | NONE =>
           report
             "E0403"
             ("linear value `" ^ #name binding ^
              "` is consumed on only one branch")
             (#span binding)
             [ "the value is still available on the other path"
             , "the Linear property requires exactly one consumption on every path"
             ]
             [ "consume `" ^ #name binding ^
               "` in both branches, for example with `consume_token` or `drop_resource`"
             , "or move the consumption after the `if`/`case` so both paths reach it"
             ])

    in
      (bindingName, placeDescription, isConstructor, reportUseAfterMove,
       linearConsumeHint, reportPlaceUseAfterMove, reportNotConsumed,
       reportBranchMismatch, reportCalledMoreThanOnce,
       reportCallLimitedStored, reportOnceToAtMost)
    end
end
