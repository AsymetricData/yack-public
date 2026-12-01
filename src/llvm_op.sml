structure LlvmOp =
struct
  open LlvmTypes
  structure B = LlvmBuild

  fun coerce (cx : LlvmCtx.t) (value : value, target : Ir.ty) =
      if #ty value = target then value
      else
        case (#ty value, target) of
          (Ir.Int sourceWidth, Ir.Int targetWidth) =>
            let
              val reg =
                if targetWidth < sourceWidth then
                  B.trunc (cx, "cast", "i" ^ Int.toString sourceWidth,
                           #text value, "i" ^ Int.toString targetWidth)
                else
                  B.sext (cx, "cast", "i" ^ Int.toString sourceWidth,
                          #text value, "i" ^ Int.toString targetWidth)
            in
              { text = reg, ty = target, const = false }
            end
        | (Ir.Float sourceWidth, Ir.Float targetWidth) =>
            let
              val reg =
                if targetWidth < sourceWidth then
                  B.fptrunc (cx, "cast", llvmTy (#ty value), #text value,
                             llvmTy target)
                else
                  B.fpext (cx, "cast", llvmTy (#ty value), #text value,
                           llvmTy target)
            in
              { text = reg, ty = target, const = false }
            end
        | (Ir.Int _, Ir.Float _) =>
            let
              val reg = B.sitofp (cx, "cast", llvmTy (#ty value), #text value,
                                  llvmTy target)
            in
              { text = reg, ty = target, const = false }
            end
        | (Ir.Bool, Ir.Int 32) =>
            let
              val reg = B.zext (cx, "cast", "i1", #text value, "i32")
            in
              { text = reg, ty = target, const = false }
            end
        | _ => value

  fun commonNumeric (left : Ir.ty, right : Ir.ty) =
    case (left, right) of
      (Ir.Float width1, Ir.Float width2) => Ir.Float (Int.max (width1, width2))
    | (Ir.Float width, Ir.Int _) => Ir.Float width
    | (Ir.Int _, Ir.Float width) => Ir.Float width
    | (Ir.Int width1, Ir.Int width2) => Ir.Int (Int.max (width1, width2))
    | _ => Ir.Int 32

  fun intComparison operator =
    case operator of
      "<" => "slt" | "<=" => "sle" | ">" => "sgt" | ">=" => "sge"
    | "=" => "eq" | "<>" => "ne" | _ => "eq"

  fun floatComparison operator =
    case operator of
      "<" => "olt" | "<=" => "ole" | ">" => "ogt" | ">=" => "oge"
    | "=" => "oeq" | "<>" => "one" | _ => "oeq"

  fun intArithmetic operator =
    case operator of
      "+" => "add" | "-" => "sub" | "*" => "mul"
    | "/" => "sdiv" | "%" => "srem" | _ => "add"

  fun floatArithmetic operator =
    case operator of
      "+" => "fadd" | "-" => "fsub" | "*" => "fmul" | "/" => "fdiv"
    | _ => "fadd"

  fun intMinLiteral width =
    case width of
      8 => "-128"
    | 16 => "-32768"
    | 32 => "-2147483648"
    | _ => "-9223372036854775808"

  fun lowerIntDivision (cx : LlvmCtx.t) (operator, width, dividend : value,
                        divisor : value) =
    let
      fun label prefix =
        LlvmEmit.freshLabel cx prefix
      val ty = llvmTy (Ir.Int width)
      val dividendText = #text dividend
      val divisorText = #text divisor
      fun abortBlock (message, prefix) =
        let
          val bad = label prefix
          val dead = label "div.dead"
        in
          B.br (cx, bad);
          B.label (cx, bad);
          B.callVoid (cx, "yack_abort_msg", "ptr " ^ message);
          B.unreachable cx;
          B.label (cx, dead)
        end
      val () =
        if not (#const divisor) then
          let
            val isZero =
              B.icmp (cx, "div.zero", "eq", ty, divisorText, "0")
            val bad = label "div.zero.abort"
            val ok = label "div.zero.ok"
          in
            B.condBrWeights (cx, isZero, bad, ok, 1, 1048575);
            B.label (cx, bad);
            B.callVoid (cx, "yack_abort_msg", "ptr @.yack_msg_div_zero");
            B.unreachable cx;
            B.label (cx, ok)
          end
        else if divisorText = "0" then
          abortBlock ("@.yack_msg_div_zero", "div.zero.abort")
        else ()
      val minText = intMinLiteral width
      val mayOverflow =
        (not (#const dividend) orelse dividendText = minText)
        andalso (not (#const divisor) orelse divisorText = "-1")
      val overflowFlag =
        if not mayOverflow then NONE
        else if #const dividend andalso #const divisor then NONE
        else
          let
            val leftFlag =
              if #const dividend then NONE
              else
                let
                  val r =
                    B.icmp (cx, "div.min", "eq", ty, dividendText, minText)
                in
                  SOME r
                end
            val rightFlag =
              if #const divisor then NONE
              else
                let
                  val r =
                    B.icmp (cx, "div.negone", "eq", ty, divisorText, "-1")
                in
                  SOME r
                end
          in
            case (leftFlag, rightFlag) of
              (SOME l, SOME r) =>
                let
                  val both =
                    B.andb (cx, "div.overflow", "i1", l, r)
                in
                  SOME both
                end
            | (SOME flag, NONE) => SOME flag
            | (NONE, SOME flag) => SOME flag
            | (NONE, NONE) => NONE
          end
    in
      if operator = "/" then
        let
          val () =
            if not mayOverflow then ()
            else
              case overflowFlag of
                NONE =>
                  abortBlock ("@.yack_msg_div_overflow", "div.overflow.abort")
              | SOME flag =>
                  let
                    val bad = label "div.overflow.abort"
                    val ok = label "div.overflow.ok"
                  in
                    B.condBrWeights (cx, flag, bad, ok, 1, 1048575);
                    B.label (cx, bad);
                    B.callVoid (cx, "yack_abort_msg",
                                "ptr @.yack_msg_div_overflow");
                    B.unreachable cx;
                    B.label (cx, ok)
                  end
        in
          B.sdiv (cx, "bin", ty, dividendText, divisorText)
        end
      else if not mayOverflow then
        B.srem (cx, "bin", ty, dividendText, divisorText)
      else
        case overflowFlag of
          NONE => "0"
        | SOME flag =>
            let
              val zeroLabel = label "div.mod.zero"
              val computeLabel = label "div.mod.compute"
              val doneLabel = label "div.mod.done"
            in
              B.condBrWeights (cx, flag, zeroLabel, computeLabel, 1, 1048575);
              B.label (cx, zeroLabel);
              B.br (cx, doneLabel);
              B.label (cx, computeLabel);
              let
                val computed =
                  B.srem (cx, "div.mod", ty, dividendText, divisorText)
              in
                B.br (cx, doneLabel);
                B.label (cx, doneLabel);
                B.phi (cx, "bin", ty,
                       [ ("0", zeroLabel), (computed, computeLabel) ])
              end
            end
    end

  fun checkedIntOp (cx : LlvmCtx.t) (intrinsic, ty, leftText, rightText) =
    let
      val pairTy = "{ " ^ ty ^ ", i1 }"
      val pair =
        B.call (cx, "arith.ovf", pairTy,
                "llvm." ^ intrinsic ^ ".with.overflow." ^ ty,
                ty ^ " " ^ leftText ^ ", " ^ ty ^ " " ^ rightText)
      val value = B.extractvalue (cx, "arith.value", pairTy, pair, 0)
      val flag = B.extractvalue (cx, "arith.flag", pairTy, pair, 1)
      val bad = LlvmEmit.freshLabel cx "arith.overflow"
      val ok = LlvmEmit.freshLabel cx "arith.ok"
    in
      B.condBrWeights (cx, flag, bad, ok, 1, 1048575);
      B.label (cx, bad);
      B.callVoid (cx, "yack_abort_msg", "ptr @.yack_msg_overflow");
      B.unreachable cx;
      B.label (cx, ok);
      value
    end

  fun checkedNarrow (cx : LlvmCtx.t) (text) =
    let
      val narrow = B.trunc (cx, "int64.to.int", "i64", text, "i32")
      val back = B.sext (cx, "int64.to.int.back", "i32", narrow, "i64")
      val same = B.icmp (cx, "int64.to.int.fits", "eq", "i64", back, text)
      val bad = LlvmEmit.freshLabel cx "narrow.overflow"
      val ok = LlvmEmit.freshLabel cx "narrow.ok"
    in
      B.condBrWeights (cx, same, ok, bad, 1048575, 1);
      B.label (cx, bad);
      B.callVoid (cx, "yack_abort_msg", "ptr @.yack_msg_overflow");
      B.unreachable cx;
      B.label (cx, ok);
      narrow
    end

  fun integerIntrinsic operator =
    case operator of
      "+" => SOME "sadd"
    | "-" => SOME "ssub"
    | "*" => SOME "smul"
    | _ => NONE

  fun intBitwise operator =
    case operator of
      "land" => SOME "and"
    | "lor" => SOME "or"
    | "lxor" => SOME "xor"
    | _ => NONE

  fun intShift operator =
    case operator of
      "lsl" => SOME "shl"
    | "lsr" => SOME "lshr"
    | "asr" => SOME "ashr"
    | _ => NONE

  fun lowerIntShift (cx : LlvmCtx.t) (intrinsic, width, left : value,
                     right : value) =
    let
      val ty = llvmTy (Ir.Int width)
      val mask = Int.toString (width - 1)
      val masked =
        if not (#const right) then NONE
        else
          case IntInf.fromString (#text right) of
            SOME number =>
              SOME (IntInf.toString
                      (IntInf.andb (number, IntInf.fromInt (width - 1))))
          | NONE => NONE
      val count =
        case masked of
          SOME text => text
        | NONE => B.binop (cx, "shift.mask", "and", ty, #text right, mask)
    in
      B.binop (cx, "bin", intrinsic, ty, #text left, count)
    end

  fun lowerIntNeg (cx : LlvmCtx.t) (value : value) =
    checkedIntOp cx ("ssub", llvmTy (#ty value), "0", #text value)

  fun lowerBin (cx : LlvmCtx.t) (operator, left : value, right : value,
                                resultTy : Ir.ty) =
      if operator = "^" then
        let
          val reg =
            B.call (cx, "concat", LlvmTypes.stringTy, "yack_string_concat",
                    typed left ^ ", " ^ typed right)
        in
          { text = reg, ty = resultTy, const = false }
        end
      else
      let
        val comparison =
          operator = "=" orelse operator = "<>" orelse
          operator = "<" orelse operator = "<=" orelse
          operator = ">" orelse operator = ">="
        val target =
          if comparison then commonNumeric (#ty left, #ty right)
          else resultTy
        val left' = coerce cx (left, target)
        val right' = coerce cx (right, target)
        val resultType = if comparison then Ir.Bool else resultTy
        val isDivision = operator = "/" orelse operator = "%"
        val resultText =
          case target of
            Ir.Int width =>
              if comparison then
                B.icmp (cx, "bin", intComparison operator, llvmTy target,
                        #text left', #text right')
              else if isDivision then
                lowerIntDivision cx (operator, width, left', right')
              else
                (case intBitwise operator of
                   SOME intrinsic =>
                     B.binop (cx, "bin", intrinsic, llvmTy target,
                              #text left', #text right')
                 | NONE =>
                     (case intShift operator of
                        SOME intrinsic =>
                          lowerIntShift cx
                            (intrinsic, width, left', right')
                      | NONE =>
                          (case integerIntrinsic operator of
                             SOME intrinsic =>
                               checkedIntOp
                                 cx (intrinsic, llvmTy target,
                                     #text left', #text right')
                           | NONE =>
                               B.binop
                                 (cx, "bin", intArithmetic operator,
                                  llvmTy target, #text left', #text right'))))
          | Ir.Float _ =>
              if comparison then
                B.fcmp (cx, "bin", floatComparison operator, llvmTy target,
                        #text left', #text right')
              else
                B.binop (cx, "bin", floatArithmetic operator, llvmTy target,
                         #text left', #text right')
          | Ir.Bool =>
              B.icmp (cx, "bin", (if operator = "<>" then "ne" else "eq"),
                      "i1", #text left', #text right')

          | _ => LlvmEmit.fresh cx "bin"
        in
          { text = resultText, ty = resultType, const = false }
        end
end
