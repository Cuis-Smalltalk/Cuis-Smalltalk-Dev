'From Cuis7.9 [latest update: #8414] on 2 December 2026 at 4:37:04 pm'!

!Debugger methodsFor: 'method creation' stamp: 'jmv 2/Dec/2026, 7:36:35 pm (UTC)'!
implement: aMessage inCategory: aCategory fromClass: aClass context: aContext

	aClass
		compile: (aMessage createStubMethodFor: aClass)
		classified: aCategory.
	aContext privRefreshWith: (aClass compiledMethodAt: aMessage selector ifAbsent: nil).
	aMessage arguments withIndexDo: [ :arg :index | aContext tempAt: index put: arg ].
	self resetContext: aContext.! !

