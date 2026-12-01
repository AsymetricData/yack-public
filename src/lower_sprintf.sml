structure LowerSprintf =
struct
  fun make (cx : LowerCtx.t) =
    let
      val report = LowerReport.report cx
      val exprType = LowerTrace.exprType

      datatype sprintfPiece =
    SprintfText of string
  | SprintfValue

      fun literalString expression =
  case expression of
    Ast.EString (text, _) => SOME text
  | Ast.EBorrow (_, _, inner, _) => literalString inner
  | _ => NONE

      fun parseSprintfFormat (span, format) =
  let
    val size = String.size format
    fun flush (start, stop, acc) =
      if stop > start then
        SprintfText (String.substring (format, start, stop - start)) :: acc
      else acc
    fun unknown (index, next) =
      let
        val text = String.substring (format, index, next - index)
      in
        report
          "E0610"
          ("unknown `sprintf` directive `" ^ text ^ "`")
          span
          ["supported directives: %d, %i, %s, %b, %f, %c, %ld, %lld and %%"]
          ["use `%%` for a literal percent sign"];
        (next, SprintfText text)
      end
    fun loop (index, start, acc) =
      if index >= size then
        List.rev (flush (start, index, acc))
      else if String.sub (format, index) = #"%" then
        let
          val acc = flush (start, index, acc)
          val next = index + 1
          val (after, piece) =
            if next >= size then unknown (index, next)
            else
              let val c = String.sub (format, next) in
                if c = #"%" then (next + 1, SprintfText "%")
                else if c = #"d" orelse c = #"i" orelse c = #"u" orelse
                        c = #"s" orelse c = #"b" orelse c = #"f" orelse
                        c = #"c" then
                  (next + 1, SprintfValue)
                else if c = #"l" andalso next + 1 < size then
                  let val d = String.sub (format, next + 1) in
                    if d = #"d" orelse d = #"u" then
                      (next + 2, SprintfValue)
                    else if d = #"f" then
                      (next + 2, SprintfValue)
                    else if d = #"l" andalso next + 2 < size then
                      let val e = String.sub (format, next + 2) in
                        if e = #"d" orelse e = #"u" then
                          (next + 3, SprintfValue)
                        else unknown (index, next + 3)
                      end
                    else unknown (index, next + 2)
                  end
                else unknown (index, next + 1)
              end
        in
          loop (after, after, piece :: acc)
        end
      else
        loop (index + 1, start, acc)
  in
    loop (0, 0, [])
  end

      fun mapi function values =
  let
    fun loop (index, []) = []
      | loop (index, value :: rest) =
          function (index, value) :: loop (index + 1, rest)
  in
    loop (0, values)
  end

      fun flattenSprintfValue value =
  case (value, exprType value) of
    (Ir.Tuple (elements, _), _) => elements
  | (_, Ir.TTuple fields) =>
      mapi
        (fn (index, fieldTy) => Ir.TupleIndex (value, index, fieldTy))
        fields
  | (_, Ir.Unit) => []
  | _ => [value]

      fun interpolatedValue expression =
        case expression of
          Ir.Borrow (_, inner, _) =>
            (case exprType inner of
               Ir.Int _ => SOME inner
             | Ir.Float _ => SOME inner
             | Ir.Bool => SOME inner
             | Ir.TString => SOME expression
             | _ => NONE)
        | _ => NONE

      fun sprintfValueText span value owned =
  case exprType value of
    Ir.Int 32 =>
      Ir.StringBuiltin ("string_of_int", [(value, false)], Ir.TString, ref (Ir.Base Ir.Current))
  | Ir.Int width =>
      Ir.StringBuiltin
        ( "int" ^ Int.toString width ^ "_to_string"
        , [(value, false)]
        , Ir.TString
        , ref (Ir.Base Ir.Current)
        )
  | Ir.Float 64 =>
      Ir.StringBuiltin ("float_to_string", [(value, false)], Ir.TString, ref (Ir.Base Ir.Current))
  | Ir.Bool =>
      Ir.If
        ( value
        , Ir.StringLit ("true", Ir.TString)
        , Ir.StringLit ("false", Ir.TString)
        , Ir.TString
        )
  | Ir.TString =>
      if owned then value
      else Ir.StringBuiltin
             ("string_copy", [(value, false)], Ir.TString,
              ref (Ir.Base Ir.Current))
  | Ir.TBorrow (Ir.TString, _) =>
      Ir.StringBuiltin ("string_copy", [(value, false)], Ir.TString, ref (Ir.Base Ir.Current))
  | ty =>
      ( report
          "E0610"
          ("`sprintf` cannot format a value of type `" ^
           Ir.tyToString ty ^ "`")
          span
          ["supported values: int, int64, float, bool and string"]
          ["convert the value before formatting it"];
        Ir.StringLit ("", Ir.TString)
      )

      fun concatStrings pieces =
  case pieces of
    [] => Ir.StringLit ("", Ir.TString)
  | [single] => single
  | first :: rest =>
      List.foldl
        (fn (piece, acc) => Ir.Bin ("^", acc, piece, Ir.TString, ref (Ir.Base Ir.Current)))
        first
        rest

      fun lowerSprintf (span, arguments, loweredArguments) =
  case (arguments, loweredArguments) of
    (formatArg :: _ :: _, _ :: value :: _) =>
      (case literalString formatArg of
         NONE =>
           ( report
               "E0610"
               "`sprintf` requires a literal format string"
               span
               ["the format is analysed when the program is compiled"]
               ["use a string literal, or build the result with `^` and `int_to_string`"]
           ; Ir.StringLit ("", Ir.TString)
           )
       | SOME format =>
           let
             val pieces = parseSprintfFormat (span, format)

             val valueSpans =
               case arguments of
                 _ :: value :: _ =>
                   (case value of
                      Ast.ETuple (values, _) => List.map Ast.exprSpan values
                    | _ => [Ast.exprSpan value])
               | _ => []
             val spanAt =
               fn index =>
                 if index < List.length valueSpans then
                   List.nth (valueSpans, index)
                 else span

             val (values, wrap, ownedTemps) =
               case value of
                 Ir.Tuple (elements, _) =>
                   let

                     fun bind (index, element) =
                       case interpolatedValue element of
                         SOME value => (value, NONE, NONE)
                       | NONE =>
                           (case element of
                              Ir.Var (name, ty, site) =>
                                ( element
                                , NONE
                                , if LowerDrop.needsDrop ty then
                                    SOME {name = name, ty = ty, skip = [], site = site}
                                  else NONE
                                )
                            | _ =>
                                let
                                  val name =
                                    "sprintf.args." ^
                                    Pos.toString (#start span) ^ "." ^
                                    Int.toString index
                                  val ty = exprType element
                                in
                                  ( Ir.Var (name, ty, NONE)
                                  , SOME (name, ty, element)
                                  , NONE
                                  )
                                end)
                     val elementsWithBindings = mapi bind elements
                     val values = List.map #1 elementsWithBindings
                     val bindings =
                       List.mapPartial
                         (fn (_, bound, _) => bound) elementsWithBindings

                     val drops =
                       List.mapPartial
                         (fn (_, _, drop) => drop) elementsWithBindings
                   in
                     ( values
                     , fn expression =>
                         Ir.Let (bindings, expression, drops)
                     , List.map #1 bindings
                     )
                   end
               | Ir.Var _ =>
                   ( flattenSprintfValue value
                   , fn expression => expression
                   , []
                   )
               | _ =>
                   (case interpolatedValue value of
                      SOME borrowed =>
                        ( flattenSprintfValue borrowed
                        , fn expression => expression
                        , []
                        )
                    | NONE =>
                        let
                          val name =
                            "sprintf.args." ^ Pos.toString (#start span)
                          val ty = exprType value
                          val argument = Ir.Var (name, ty, NONE)
                        in
                          ( flattenSprintfValue argument
                          , fn expression =>
                              Ir.Let ([(name, ty, value)], expression, [])
                          , [name]
                          )
                        end)
             fun isOwnedTemp expression =
               case expression of
                 Ir.Var (name, _, _) =>
                   List.exists (fn candidate => candidate = name) ownedTemps
               | _ => false
             fun render (remainingPieces, remainingValues, consumed, acc) =
               case remainingPieces of
                 [] =>
                   (case remainingValues of
                      [] => List.rev acc
                    | _ =>
                        ( report
                            "E0610"
                            "`sprintf` received more values than format directives"
                            span
                            ["the extra value is ignored"]
                            ["add a matching directive to the format string"]
                        ; List.rev acc
                        ))
               | SprintfText text :: rest =>
                   render
                     ( rest, remainingValues, consumed
                     , Ir.StringLit (text, Ir.TString) :: acc
                     )
               | SprintfValue :: rest =>
                   (case remainingValues of
                      [] =>
                        ( report
                            "E0610"
                            "`sprintf` format has more directives than values"
                            span
                            ["missing value for this directive"]
                            ["pass one more value, or remove the directive"]
                        ; render (rest, [], consumed, acc)
                        )
                    | nextValue :: moreValues =>
                        render
                          ( rest, moreValues, consumed + 1
                          , sprintfValueText (spanAt consumed) nextValue
                              (isOwnedTemp nextValue) :: acc
                          ))
           in
             wrap (concatStrings (render (pieces, values, 0, [])))
           end)
  | _ => Ir.StringLit ("", Ir.TString)

    in
      lowerSprintf
    end
end
