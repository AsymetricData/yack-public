structure DriverSelect =
struct
  type state =
    { selected : int
    , typed : string
    , message : string
    }

  fun choose
        { count : int
        , initial : int
        , resolve : string -> int option
        , draw : state -> unit
        , redrawLines : int
        , invalidMessage : string -> string
        } : int option =
    if count <= 0 then NONE
    else
      let
        fun backspace text =
          if String.size text = 0 then ""
          else String.substring (text, 0, String.size text - 1)
        fun wrap index =
          if index < 0 then count - 1
          else if index >= count then 0
          else index
        fun withHiddenCursor action =
          let
            val _ = TextIO.output (TextIO.stdOut, DriverTerm.hideCursor)
            val result =
              action ()
                handle ex =>
                  (TextIO.output (TextIO.stdOut, DriverTerm.showCursor); raise ex)
          in
            TextIO.output (TextIO.stdOut, DriverTerm.showCursor);
            result
          end
        fun loop first selected typed message =
          ( if first then () else
              TextIO.output
                (TextIO.stdOut, DriverTerm.repaint redrawLines)
          ; draw { selected = selected, typed = typed, message = message }
          ; TextIO.flushOut TextIO.stdOut
          ; case DriverTerm.readKey () of
              NONE => NONE
            | SOME DriverTerm.Interrupt => NONE
            | SOME DriverTerm.Enter =>
                if typed = "" then SOME selected
                else
                  (case resolve typed of
                     SOME index => SOME index
                   | NONE => loop false selected "" (invalidMessage typed))
            | SOME DriverTerm.Up => loop false (wrap (selected - 1)) "" ""
            | SOME DriverTerm.Down => loop false (wrap (selected + 1)) "" ""
            | SOME DriverTerm.Home => loop false 0 "" ""
            | SOME DriverTerm.End => loop false (count - 1) "" ""
            | SOME DriverTerm.Backspace =>
                loop false selected (backspace typed) ""
            | SOME (DriverTerm.Character character) =>
                if Char.isPrint character then
                  loop false selected (typed ^ String.str character) ""
                else loop false selected typed message
            | SOME _ => loop false selected typed message
          )
      in
        DriverTerm.withRawStdin
          (fn () =>
            withHiddenCursor
              (fn () => loop true (wrap initial) "" ""))
      end
end
