structure DriverTerm =
struct
  datatype key =
      Character of char
    | Enter
    | Up
    | Down
    | Left
    | Right
    | Home
    | End
    | Tab
    | Backspace
    | Delete
    | Escape
    | Interrupt
    | Unknown of int list

  fun withRawStdin action =
    let
      val fd = Posix.FileSys.stdin
      val original = Posix.TTY.TC.getattr fd
      val fields = Posix.TTY.fieldsOf original
      open Posix.TTY

      val raw =
        termios
          { iflag =
              I.clear
                (I.flags
                   [ I.brkint, I.icrnl, I.ignbrk, I.igncr, I.inlcr, I.inpck
                   , I.istrip, I.ixoff, I.ixon, I.parmrk ],
                 #iflag fields)
          ,

            oflag = #oflag fields
          , cflag = #cflag fields
          , lflag =
              L.clear
                (L.flags [L.echo, L.echoe, L.echok, L.icanon, L.iexten, L.isig],
                 #lflag fields)
          , cc = V.update (#cc fields, [ (V.min, Char.chr 1)
                                       , (V.time, Char.chr 0) ])
          , ispeed = #ispeed fields
          , ospeed = #ospeed fields
          }
      val _ = TC.setattr (fd, TC.sanow, raw)
      fun restore () =
        ( TC.setattr (fd, TC.sanow, original)
          handle _ => ()
        )
      val result =
        action ()
          handle ex => (restore (); raise ex)
    in
      restore ();
      result
    end

  fun readByte () =
    let
      val bytes = Posix.IO.readVec (Posix.FileSys.stdin, 1)
    in
      if Word8Vector.length bytes = 0 then NONE
      else SOME (Word8.toInt (Word8Vector.sub (bytes, 0)))
    end

  fun decodeEscape () =
    case readByte () of
      NONE => SOME Escape
    | SOME 91 =>
        (case readByte () of
           SOME 65 => SOME Up
         | SOME 66 => SOME Down
         | SOME 67 => SOME Right
         | SOME 68 => SOME Left
         | SOME 72 => SOME Home
         | SOME 70 => SOME End
         | SOME 51 =>
             (case readByte () of
                SOME 126 => SOME Delete
              | _ => SOME (Unknown [27, 91, 51]))
         | SOME other => SOME (Unknown [27, 91, other])
         | NONE => SOME Escape)
    | SOME 79 =>
        (case readByte () of
           SOME 65 => SOME Up
         | SOME 66 => SOME Down
         | SOME 67 => SOME Right
         | SOME 68 => SOME Left
         | SOME 72 => SOME Home
         | SOME 70 => SOME End
         | SOME other => SOME (Unknown [27, 79, other])
         | NONE => SOME Escape)
    | SOME other => SOME (Unknown [27, other])

  fun readKey () =
    case readByte () of
      NONE => NONE
    | SOME 3 => SOME Interrupt
    | SOME 4 => SOME Interrupt
    | SOME 13 => SOME Enter
    | SOME 10 => SOME Enter
    | SOME 9 => SOME Tab
    | SOME 8 => SOME Backspace
    | SOME 127 => SOME Backspace
    | SOME 27 => decodeEscape ()
    | SOME byte => SOME (Character (Char.chr byte))

  fun moveUp count =
    if count <= 0 then ""
    else "\027[" ^ Int.toString count ^ "A"

  val clearBelow = "\027[J"
  val hideCursor = "\027[?25l"
  val showCursor = "\027[?25h"

  fun repaint count = "\r" ^ moveUp count ^ clearBelow
end
