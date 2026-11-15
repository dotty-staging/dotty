          methodCallsites += (call, callee.fold(
            w => UnknownCallsite(
              callsiteInstruction = call,
              callsiteMethod = methodNode,
              callsiteClass = definingClass,
              argInfos = argInfos,
              callsitePosition = pos,
              warning = w
            ),
            c => KnownCallsite(
                   callsiteInstruction = call,
                   callsiteMethod = methodNode,
                   callsiteClass = definingClass,
                   callee = c,
                   argInfos = argInfos,
                   callsiteStackHeight = typeAnalyzer.frameAt(call).getStackSize,
                   receiverKnownNotNull = receiverNotNull,
                   callsitePosition = pos,
                   annotatedInline = inlineAnnotatedCallsites(call),
                   annotatedNoInline = noInlineAnnotatedCallsites(call)
                 )
          ))
