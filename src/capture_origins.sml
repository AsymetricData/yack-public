structure CaptureOrigins =
struct
  type origin =
    { capture : string
    , useSpan : Diag.span
    , callee : string
    , param : string
    , paramType : string
    }

  val table : (Diag.span * origin) list ref = ref []

  fun reset () = table := []

  fun add (span, origin) = table := (span, origin) :: !table

  fun find span =
    case List.find (fn (candidate, _) => candidate = span) (!table) of
      SOME (_, origin) => SOME origin
    | NONE => NONE

  type diagnostic =
    { code : string
    , message : string
    , notes : string list
    , hints : string list
    }

  fun diagnostic (origin : origin) : diagnostic =
    let
      val {capture, callee, param, paramType, ...} = origin
      val note =
        if String.isPrefix "@(" paramType then
          "`" ^ param ^ "` is declared `" ^ paramType ^
          "`: it may be called zero times"
        else
          "`" ^ param ^
          "` is a plain function parameter: it may be called zero times"
    in
      { code = "E0522"
      , message =
          "lambda passed to `" ^ param ^ "` of `" ^ callee ^
          "` captures Linear value `" ^ capture ^ "`, but `" ^ callee ^
          "` may not call it"
      , notes =
          [ note
          , "the captured value would then never be consumed"
          ]
      , hints =
          [ "consume `" ^ capture ^ "` outside the lambda, or declare `" ^
            param ^ "` as `!(...)` so `" ^ callee ^
            "` must call it exactly once"
          ]
      }
    end
end
