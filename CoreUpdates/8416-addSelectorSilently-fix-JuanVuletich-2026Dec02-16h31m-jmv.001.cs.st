'From Cuis7.9 [latest update: #8414] on 2 December 2026 at 4:33:21 pm'!

!Behavior methodsFor: 'method dictionary' stamp: 'jmv 2/Dec/2026, 6:01:28 pm (UTC)'!
!methodProperties: {#libraryName -> #MinimalKernel05ClassAndMethodCreation}!
addSelectorSilently: selector withMethod: compiledMethod 
	"Add the message selector with the corresponding compiled method to the 
	receiver's method dictionary.
	Do this without sending system change notifications"

	| oldMethodOrNil |
	oldMethodOrNil := self methodDict at: selector ifAbsent: nil.
	self methodDict at: selector put: compiledMethod.

	"Now flush Squeak's method cache, either by selector or by method"
	oldMethodOrNil ifNotNil: [oldMethodOrNil flushCache].
	selector flushCache.! !

