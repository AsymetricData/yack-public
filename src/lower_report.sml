structure LowerReport =
struct
  fun report (cx : LowerCtx.t) code message span notes hints =
    let
      val diagnostics = #diagnostics cx
    in
      diagnostics :=
        Diag.error (code, message, span, notes, hints) :: !diagnostics
    end

  fun reportOnce (cx : LowerCtx.t) key code message span notes hints =
    if StringSet.insert (#reported cx, key) then
      report cx code message span notes hints
    else ()
end
