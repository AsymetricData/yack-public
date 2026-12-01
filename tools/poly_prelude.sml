structure Int64 =
struct
  open LargeInt
  val minInt : int option = SOME (~9223372036854775808)
  val maxInt : int option = SOME 9223372036854775807
  val precision = SOME 64
  fun check (x : int) =
    if x < ~9223372036854775808 orelse x > 9223372036854775807
    then raise Overflow else x
  fun fromLarge x = check x
  fun toLarge x = x
  fun fromString s = Option.map check (LargeInt.fromString s)
  fun scan radix getc = fn st =>
    case LargeInt.scan radix getc st of
        NONE => NONE
      | SOME (x, rest) => SOME (check x, rest)
  fun a + b = check (LargeInt.+ (a, b))
  fun a - b = check (LargeInt.- (a, b))
  fun a * b = check (LargeInt.* (a, b))
  fun ~ a = check (LargeInt.~ a)
end

structure CommandLine =
struct
  val name = CommandLine.name
  fun arguments () =
    case Option.mapPartial Int.fromString (OS.Process.getEnv "YACK_POLY_ARGC") of
        NONE => CommandLine.arguments ()
      | SOME n =>
          List.tabulate (n, fn i =>
            getOpt (OS.Process.getEnv ("YACK_POLY_ARG_" ^ Int.toString i), ""))
end

structure General =
struct
  open General
  fun exnMessage (Fail msg) = "Fail: " ^ msg
    | exnMessage e = General.exnMessage e
end
val exnMessage = General.exnMessage
