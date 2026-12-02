'From Cuis7.9 [latest update: #8414] on 2 December 2026 at 4:57:26 pm'!

!ClassDescription methodsFor: 'initialization' stamp: 'jmv 2/Dec/2026, 7:57:00 pm (UTC)'!
canUpdateFrom: oldClass
	"If some compiled method that will become invalid is currently being executed,
	the shape conversion of instances is extremely insecure.
	Answer if migration of instances looks safe"
	| answer oldMethod oldMethodClass newMethodClass newMethod |
	answer := true.
	Processor 
		processesDo: [ :p | ]
		withStackFramestDo: [ :process :context |
			(context receiver isKindOf: oldClass) ifTrue: [
				oldMethod := context method.
				oldMethodClass := oldMethod methodClass.
				self withAllSubclassesDo: [ :c |
					c name = oldMethodClass name ifTrue: [
						newMethodClass := c ]].
				newMethod := newMethodClass compiledMethodAt: oldMethod selector ifAbsent: nil.
				oldMethod = newMethod ifFalse: [
					('Class reshaping: ', context receiver class name, ' has some instance running #', oldMethod selector, '. This CompiledMethod would become invalid.') print.
					answer := false ].
				]]
		runningProcessSearchStart: nil.
	^answer! !

