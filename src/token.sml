structure Token =
struct

  datatype interpPiece = PText of string | PCode of string * int

  datatype kind =
      IntLit of string
    | FloatLit of string
    | StringLit of string
    | InterpString of interpPiece list

    | ExtPoint of string * string
    | ExtAttr of string * string
    | Ident of string
    | Keyword of string
    | Punct of string
    | Op of string

    | TryElse
    | TyVar of string * bool

    | NatVar of string
    | Eof

  type t = {kind : kind, span : Diag.span}

  fun kindName (IntLit _) = "IntLit"
    | kindName (FloatLit _) = "FloatLit"
    | kindName (StringLit _) = "StringLit"
    | kindName (InterpString _) = "InterpString"
    | kindName (ExtPoint _) = "ExtPoint"
    | kindName (ExtAttr _) = "ExtAttr"
    | kindName (Ident _) = "Ident"
    | kindName (Keyword _) = "Keyword"
    | kindName (Punct _) = "Punct"
    | kindName (Op _) = "Op"
    | kindName TryElse = "TryElse"
    | kindName (TyVar _) = "TyVar"
    | kindName (NatVar _) = "NatVar"
    | kindName Eof = "Eof"

  fun interpPieceToString piece =
    case piece of
      PText text => text
    | PCode (code, _) => "${" ^ code ^ "}"

  fun extensionText prefix (name, payload) =
    prefix ^ name ^ (if payload = "" then "" else " " ^ payload) ^ "]"

  fun kindToString (IntLit text) = text
    | kindToString (FloatLit text) = text
    | kindToString (StringLit text) = "\"" ^ text ^ "\""
    | kindToString (InterpString pieces) =
        "\"" ^ String.concat (List.map interpPieceToString pieces) ^ "\""
    | kindToString (ExtPoint extension) = extensionText "[%" extension
    | kindToString (ExtAttr extension) = extensionText "[@@" extension
    | kindToString (Ident text) = text
    | kindToString (Keyword text) = text
    | kindToString (Punct text) = text
    | kindToString (Op text) = text
    | kindToString TryElse = "?:"
    | kindToString (TyVar (name, equality)) =
        (if equality then "''" else "'") ^ name
    | kindToString (NatVar name) = "#" ^ name
    | kindToString Eof = "end of file"

  fun describe (t : t) = "`" ^ kindToString (#kind t) ^ "`"

  fun isKeyword word ({kind = Keyword actual, ...} : t) = word = actual
    | isKeyword _ _ = false
  fun isPunct punct ({kind = Punct actual, ...} : t) = punct = actual
    | isPunct _ _ = false
  fun isIdent ({kind = Ident _, ...} : t) = true
    | isIdent _ = false

  fun identOf ({kind = Ident text, ...} : t) = SOME text
    | identOf _ = NONE

  fun tyVarOf ({kind = TyVar (name, equality), ...} : t) =
        SOME (name, equality)
    | tyVarOf _ = NONE

  fun natVarOf ({kind = NatVar name, ...} : t) = SOME name
    | natVarOf _ = NONE

  fun startOf ({span = {start, ...}, ...} : t) = start
  fun stopOf ({span = {stop, ...}, ...} : t) = stop
end
