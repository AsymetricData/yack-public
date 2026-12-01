structure Llvm =
struct

  val debugAlloc = ref false

  fun setDebugAlloc value = debugAlloc := value

  val intText = LlvmEmit.intText

  fun generate (mode : Memory.mode, reserve : Int64.int, program : Ir.program) =
    let
      val functions = #functions program

      val cx =
        LlvmCtx.make
          { mode = mode
          , program = program
          }

      val (lowerFunction, generateDropFunction, generateOwnerDropFunction,
           generateCopyFunction, generateRootFunction, generateStoreFunction) =
        LlvmFunction.lowerFunctionWith cx
      val _ = (#lowerExprRef cx) := SOME (LlvmExpr.lowerExpr cx)
      val _ = List.app lowerFunction functions
      val _ = List.app generateDropFunction (#datatypes cx)
      val _ = if #stackMode cx then
                List.app generateOwnerDropFunction (#datatypes cx)
              else ()
      val _ = List.app generateCopyFunction (#datatypes cx)
      val _ = List.app generateRootFunction (#datatypes cx)
      val _ = if #stackMode cx then
                List.app generateStoreFunction (#datatypes cx)
              else ()

      val _ = List.app (fn entry => LlvmClosure.emitAdapter (cx, entry))
                (LlvmClosure.registrations cx)
      val _ = List.app (fn entry => LlvmClosure.emitDynamicAdapter (cx, entry))
                (LlvmClosure.dynamicRegistrations cx)

      val _ = LlvmBuiltinSys.emitThreadValueEntries cx

      val _ = if !(#dynOnceDropNeeded cx) then
                LlvmClosure.emitDynamicDrop (cx, Ir.Once)
              else ()
      val _ = if !(#dynAtMostDropNeeded cx) then
                LlvmClosure.emitDynamicDrop (cx, Ir.AtMost)
              else ()

      val _ = List.app (fn entry => LlvmClosure.emitCapturingCall (cx, entry))
                (LlvmClosure.capturingRegistrations cx)
      val _ = List.app
                (fn entry =>
                   LlvmClosure.emitCapturingDrop
                     (LlvmDrop.needsDrop, LlvmDrop.dropValue, cx, entry))
                (LlvmClosure.capturingRegistrations cx)
    in
      LlvmModule.assemble (cx, program, reserve, !debugAlloc)
    end
end
