'From Cuis7.9 [latest update: #8401] on 29 November 2026 at 9:46:36 pm'!

!ContextPart methodsFor: 'debugger access' stamp: 'jar 29/Nov/2026, 9:20:18 am (UTC)'!
genuineCalleeOf: aContext
	"Return the context whose genuine sender is aContext.  Return nil if aContext is on top.  Raise error if aContext is not in process chain."

	self == aContext ifTrue: [^ nil].
	(self hasSender: aContext) ifFalse: [self error: 'aContext not in context chain'].
	^self findContextSuchThat: [:c | c genuineSender == aContext]! !

!ContextPart methodsFor: 'debugger access' stamp: 'jar 14/Nov/2026, 7:21:22 am (UTC)'!
genuineSender
	"Answer the context that sent the message that created the receiver."

	^(sender notNil and: [sender isGuardContext]) ifTrue: [sender genuineSender] ifFalse: [sender]! !

!ContextPart methodsFor: 'private' stamp: 'jar 25/Nov/2026, 3:04:26 pm (UTC)'!
adjustReturn: aContext
	"Adjust the return target for stepping over non-local returns."
	
	"answer the return target for stepping over a ^-return (#aboutToReturn:through: context)"
	(aContext selector == #aboutToReturn:through: and: [aContext closure isNil])
		ifTrue: [^aContext receiver home].  "receiver home is the context to be returned from after completing unwind"

	"adjust the return target for stepping over aContext if this is a non-local return attempting to illegally resume inside an unwind in progress;
	NB: there may be multiple nested unwinds in progress; check each of them recursively"
	(self findContextSuchThat: #isUnwindExecutor)  "i.e. #unwindAndResume:evaluating: context"
		ifNotNil:  "check if aContext aims to return inside an unwind in progress, i.e. between ctx and resumeContext"
			[:unwindExec | | resumeContext |  "context chain between ctx and resumeContext is being unwound"
				resumeContext := unwindExec tempAt: 1.  "(ctx tempAt: 1) is the context to be resumed after completing the unwind"
				((unwindExec hasContext: aContext) and: [aContext hasSender: resumeContext])
					ifTrue: [^aContext findContextSuchThat: [:c | c genuineSender == resumeContext]]  "find callee"
					ifFalse: [^resumeContext adjustReturn: aContext]].  "keep searching the context chain"

	"if none of the above conditions is satisfied, no adjustment is necessary"
	^aContext! !

!ContextPart methodsFor: 'private' stamp: 'jar 14/Nov/2026, 7:41:05 am (UTC)'!
isGuardContext

	^(self isUnwindContext and: [(self tempAt: 4) notNil]) or: [self isHandlerContext and: [(self tempAt: 3) notNil]]! !

!ContextPart methodsFor: 'private' stamp: 'jar 29/Nov/2026, 9:23:50 am (UTC)'!
isUnwindAbort

	^self selector == #aboutToReturn:through: and: [self closure isNil]! !

!ContextPart methodsFor: 'private' stamp: 'jar 29/Nov/2026, 9:23:59 am (UTC)'!
isUnwindExecutor

	^self selector == #unwindAndResume:evaluating: and: [self closure isNil]! !


!BlockClosure methodsFor: 'exceptions' stamp: 'jar 14/Nov/2026, 7:13:17 am (UTC)'!
!methodProperties: {#libraryName -> #MinimalKernel01}!
ensure: aBlock
	"Evaluate a termination block after evaluating the receiver, regardless of
	 whether the receiver's evaluation completes.  N.B.  This method is *not*
	 implemented as a primitive.  Primitive 198 always fails.  The VM uses prim
	 198 in a context's method as the mark for an ensure:/ifCurtailed: activation."

	| completionStatus returnValue isGuard |
	<primitive: 198>
	returnValue := self valueNoContextSwitch.
	completionStatus ifNil:[
		completionStatus := #unwindRunnable.
		aBlock value.
	].
	^returnValue

"The completionStatus temporary variable tracks the progress of the #ensure:/#ifCurtailed: contexts execution using values:
	nil | #unwindRunnable | #unwindComplete
nil indicates the receiver block execution is in progress, #unwindRunnable indicates the receiver block execution has finished but the unwind block (the argument) is still in progress, and #unwindComplete indicates the execution of the unwind block has finished.

The completionStatus variable is being used by the unwinding machinery (#unwindAndResume:evaluating:, #unwindTo:safely:, and #finishIncompleteUnwindsUpTo:) during abnormal termination (i.e. non-local return or termination) to find all unexecuted or partially executed unwind blocks in the sender chain that need to be executed. Note that during an abnormal termination the sender chain is not executed, but only searched for unwind contexts that may contain unexecuted unwind blocks. The completionStatus variable is then accessed by the execution machinery via `ctx tempAt: 2` and the unwind block (#ensure:/#ifCurtailed: argument) as `ctx tempAt: 2`, where ctx refers to the #ensure:/#ifCurtailed: context found in the sender chain.

Originally, only two values (nil | true) were used to indicate whether the receiver block had already run. We introduce a third value to mark the completion of unwind blocks to prevent erroneous repeat evaluation of unwind blocks during process termination. The VM may suspend the execution of the #unwindAndResume:evaluating: or #unwindTo:safely: methods at the suspension point at the target of the backward jump. Without tracking the completion status of unwind blocks, the #finishIncompleteUnwindsUpTo: would incorrectly evaluate the unwind block twice when the process was terminated at such a suspension point. See also #testTerminateEverywhere tests."! !

!BlockClosure methodsFor: 'exceptions' stamp: 'jar 14/Nov/2026, 7:13:45 am (UTC)'!
ifCurtailed: aBlock
	"Evaluate the receiver with an abnormal termination action.
	 Evaluate aBlock only if execution is unwound during execution
	 of the receiver.  If execution of the receiver finishes normally do
	 not evaluate aBlock.  N.B.  This method is *not* implemented as a
	 primitive.  Primitive 198 always fails.  The VM uses prim 198 in a
	 context's method as the mark for an ensure:/ifCurtailed: activation."
	| completionStatus returnValue isGuard |
	<primitive: 198>
	returnValue := self valueNoContextSwitch.
	completionStatus := #unwindRunnable.
	^returnValue! !

!BlockClosure methodsFor: 'exceptions' stamp: 'jar 14/Nov/2026, 7:15:20 am (UTC)'!
on: exception do: handlerAction
	"Evaluate the receiver in the scope of an exception handler.
	The following primitive is just a marker used to find the error handling context. 
	See MethodContext>>#isHandlerOrSignalingContext. "

	| isGuard |
	<primitive: 199>  
	^ self value! !


!ContextPart methodsFor: 'controlling' stamp: 'jar 14/Nov/2026, 7:26:08 am (UTC)'!
return: value
	"Unwind thisContext to self's sender and resume with value as result of last send.
	 Execute any unwind blocks while unwinding.
	 ASSUMES self's sender is a sender of thisContext."

	^thisContext unwindAndResume: self genuineSender evaluating: [value]! !

!ContextPart methodsFor: 'controlling' stamp: 'jar 14/Nov/2026, 7:27:55 am (UTC)'!
returnEvaluating: aBlock
	"Unwind thisContext to self's sender and resume with aBlock value as result of last send'.
	 Execute any unwind blocks while unwinding.
	 ASSUMES self's sender is a sender of thisContext."

	^thisContext unwindAndResume: self genuineSender evaluating: aBlock! !

!ContextPart methodsFor: 'controlling' stamp: 'jar 29/Nov/2026, 6:28:08 pm (UTC)'!
runUntilErrorOrReturnFrom: aSenderContext
	"ASSUMES aSenderContext is a sender of self.  Execute self's stack until aSenderContext returns or an unhandled exception is raised.  Return a pair containing the new top context and a possibly nil exception.  The exception is not nil if it was raised before aSenderContext returned and it was not handled.  The exception is returned rather than openning the debugger, giving the caller the choice of how to handle it."
	"Self is run by jumping directly to it (the active process abandons thisContext and executes self).  However, before jumping to self we insert an ensure block under aSenderContext that jumps back to thisContext when evaluated.  We also insert an exception handler under aSenderContext that jumps back to thisContext when an unhandled exception is raised.  In either case, the inserted ensure and exception handler are removed once control jumps back to thisContext."

	| back returnTarget insertGuards errorGuard returnGuard jumpBack |
	aSenderContext method isQuick ifTrue: [ 
		^ {aSenderContext step. nil}
	].
	
	back := thisContext sender.
	returnTarget := self adjustReturn: aSenderContext.  "adjust return target to avoid illegal non-local returns"
	insertGuards := errorGuard := returnGuard := nil. "initialize to avoid warnings when saving the method"

	jumpBack := [:returnValue |  "save this as a closure rather than a method"
		returnGuard sender ifNotNil: [:ctx | ctx push: returnValue]. "push return value to the new suspended context of the debugged process"
		back push: {returnGuard sender. nil}; jump].  "return the new suspended context of the debugged process to the debugger"
	
	"Insert ensure and exception handler contexts under returnTarget"
	(insertGuards := "save this block because we need to reuse it recursively"
		"Catch unhandled errors in order to pause execution and hand over control back to the simulator."
		[errorGuard := returnTarget insertSender: (ContextPart
			contextOn: UnhandledError, UnhandledHalt do: [:ex |
				returnTarget terminateTo: returnTarget genuineSender.  "remove deployed guard contexts"
				Debugger updateDebuggersLeadingTo: aSenderContext for: ex exception.
				back push: {thisContext. ex exception}; jump.  "return control back to the debugger"
				ex resumeUnchecked: nil]).  "this is new suspended context; simulation will continue here"
		errorGuard tempAt: 3 put: #errorGuard.  "mark the context as a guard context"
		"Catch normal and non-local returns crossing the return guard."
		returnGuard := errorGuard insertSender: (ContextPart
			contextEnsure: [| exec |
				(exec := thisContext sender) isUnwindExecutor  "caught normal or non-local return?"
					ifFalse: [jumpBack value: (returnGuard tempAt: 3)]  "caught normal return, jump back to the debugger"
					ifTrue:  "caught non-local return or a return guard executing its unwind block during unwind; also see Note"
						[(exec hasSender: (returnTarget := exec genuineCalleeOf: (exec tempAt: 1)))
							ifTrue: insertGuards  "caught non-local return, deploy new guards under that distant returnTarget and return to continue unwinding"
							ifFalse:
								[self assert: exec sender == returnGuard.  "NB: we assume this is the only remaining situation here"
								jumpBack value: (exec tempAt: 2) value]]]).  "caught return guard executing itself inside unwind, time to leave"
		returnGuard tempAt: 4 put: #returnGuard]) value.
	
	self jump  "Control jumps to self now and will eventually jump back directly to thisContext sender (e.g. #complete: context)."! !


!MethodContext methodsFor: 'private' stamp: 'jar 14/Nov/2026, 7:25:28 am (UTC)'!
aboutToReturn: result through: firstUnwindContext 
	"Called from VM when an unwindBlock is found between self and its home.
	 Return to home's sender, executing unwind blocks on the way."

	^firstUnwindContext unwindAndResume: self home genuineSender evaluating: [result]! !


!Process methodsFor: 'simulate execution' stamp: 'jar 29/Nov/2026, 9:18:02 am (UTC)'!
complete: aContext 
	"Run self until aContext is popped or an unhandled error is raised.  Return self's new top context, unless an unhandled error was raised then return to the signaler context (rather than open a debugger)."
	
	| ctxt pair error |
	ctxt := suspendedContext.
	suspendedContext := nil.  "disable this process while running its stack in active process below"
	pair := Processor activeProcess
				evaluate: [ctxt runUntilErrorOrReturnFrom: aContext]
				onBehalfOf: self.
	suspendedContext := pair first.
	error := pair second.
	error ifNotNil: [self step: error signalerContext].
	^ suspendedContext! !

