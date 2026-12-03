'From Cuis7.9 [latest update: #8421] on 3 December 2026 at 4:32:16 pm'!

!CompiledMethod methodsFor: 'time stamp' stamp: 'jmv 3/Dec/2026, 7:09:42 pm (UTC)'!
categoryAsSaved
	"Answer the authoring time-stamp for the given method, retrieved from the sources or changes file.
	Answer the empty string if no time stamp is available.
	(Object compiledMethodAt: #printString) categoryAsSaved
	"

	CodeHistory current
		methodSourceAndMetadataFor: self historyPointer
		intoMethodDefinition: [ :methodSource :methodCategory :authorAndStampAsSaved :methodPropertiesString |
			^methodCategory ]
		methodRemoval: []
		priorReferenceInto: [:p |].! !


!CompiledMethod class methodsFor: 'source code management aux' stamp: 'jmv 3/Dec/2026, 7:05:29 pm (UTC)'!
categoryFrom: tokens

	^self field: #methodsFor: from: tokens ifAbsentOrNil: [ '' ]	
	
! !


!CompiledMethod methodsFor: 'source code management' stamp: 'jmv 3/Dec/2026, 7:08:36 pm (UTC)'!
sourceOrDecompiled
	"Answer source code. If not available, answer decompiled code.
	(Object compiledMethodAt: #printString) sourceOrDecompiled
	"

	| answer |
	answer := nil.
	CodeHistory current
		methodSourceAndMetadataFor: self historyPointer
		intoMethodDefinition: [ :methodSource :methodCategory :authorAndStampAsSaved :methodPropertiesString |
			answer := methodSource ]
		methodRemoval: []
		priorReferenceInto: [:p |].
		
	^answer ifNil: [ self decompileString ]! !

!CompiledMethod methodsFor: 'time stamp' stamp: 'jmv 3/Dec/2026, 7:08:24 pm (UTC)'!
authorAndStampAsSaved
	"Answer the authoring time-stamp for the given method, retrieved from the sources or changes file.
	Answer the empty string if no time stamp is available.
	(Object compiledMethodAt: #printString) authorAndStampAsSaved
	(Object compiledMethodAt: #printString) authorAndStampLocalTZ
	(Object compiledMethodAt: #printString) authorAndStampUTC
	"

	CodeHistory current
		methodSourceAndMetadataFor: self historyPointer
		intoMethodDefinition: [ :methodSource :methodCategory :authorAndStampAsSaved :methodPropertiesString |
			^authorAndStampAsSaved ]
		methodRemoval: []
		priorReferenceInto: [:p |].! !


!MethodVersionsBrowser methodsFor: 'init & update' stamp: 'jmv 3/Dec/2026, 7:08:53 pm (UTC)'!
scanVersionsOf: method class: class meta: meta category: category selector: selector
	| historyPointer nextHistoryPointer methodProperties authorAndStampLocalTZ |

	selectorOfMethod := selector.
	currentCompiledMethod := method.
	classOfMethod := meta ifTrue: [class class] ifFalse: [class].
	changeList := OrderedCollection new.
	list := OrderedCollection new.
	listIndex := 0.

	historyPointer := method historyPointer.
	[ historyPointer = 0 ] whileFalse: [
		nextHistoryPointer := 0.
		CodeHistory current
			methodSourceAndMetadataFor: historyPointer
			intoMethodDefinition: [ :methodSource :methodCategory :authorAndStampAsSaved :methodPropertiesString |
				"If there is no source and the following are not available, they will be '' and nil."
				authorAndStampLocalTZ := CompiledMethod authorAndStampLocalTZ: authorAndStampAsSaved.
				authorAndStampLocalTZ ifEmpty: [ authorAndStampLocalTZ := '--No timestamp or author--' ].
				methodProperties := Compiler evaluate: methodPropertiesString.
				self addItem:
						(MethodDefinitionChange new
							class: class name category: category meta: meta stamp: authorAndStampLocalTZ
							properties: (methodProperties ifNil: [#()])
							selector: selectorOfMethod
							string: (methodSource ifNil: ['"No source code"']))
					text:
						"Maybe add an indication of library from where this version was loaded."
						authorAndStampLocalTZ , ' ' , class name , (meta ifTrue: [' class '] ifFalse: [' ']) , selector
						, (methodProperties ifNil: [''] ifNotNil: [' [methodProperties: ', methodPropertiesString, '] '])]
			methodRemoval: [
				self addItem: (MethodDeletionChange new methodReference:
										(MethodReference class: classOfMethod selector: selectorOfMethod))
					text: '---------- method removal: ' , class name , (meta ifTrue: [' class '] ifFalse: [' ']) , selector ]
			priorReferenceInto: [ :p |
				"If no previous version in CodeHistory, take it from method preamble in .changes if present.
				(these will most likely be completely removed in Cuis 8.0)"
				nextHistoryPointer := p ].
		CodeHistory current
			previousAndNextFrom: historyPointer
			into: [ :p :n | p = 0 ifFalse: [ nextHistoryPointer := p ]].
		historyPointer := nextHistoryPointer ].! !


!CodeHistory methodsFor: 'services' stamp: 'jmv 3/Dec/2026, 7:08:02 pm (UTC)'!
methodSourceAndMetadataFor: methodHistoryPointer intoMethodDefinition: methodDefinitionBlock methodRemoval: methodRemovalBlock priorReferenceInto: priorRefBlock
	"Always evaluate just either methodDefinitionBlock or methodRemovalBlock. Never both, never none.
	Evaluate priorRefBlock only if there is a prior version reference in the preable. (Note: these will most likely be completely removed in Cuis 8.0)"

	| preamble methodPropertiesString methodSource tokens methodCategory authorAndStampAsSaved priorHistoryPointer |
	methodSource := nil.
	methodCategory := nil.
	authorAndStampAsSaved := ''.
	methodPropertiesString := ''.
	
	methodHistoryPointer = 0 ifTrue: [
		"historyPointer holds no information. It is still a method definition."
		^methodDefinitionBlock value: methodSource value: authorAndStampAsSaved value: methodPropertiesString ].
	
	preamble := nil.
	self
		indexAndPositionFrom: methodHistoryPointer
		intoSourcesFiles: [ :fileIndex :position |
			 (SourceFiles at: fileIndex) name asFullFileEntry readStreamDo: [ :sourceStream |
				CodeHistory methodPreamblePropertiesAndSourceFrom: sourceStream at: position into: [ :pr :ps :s |
					preamble := pr. methodPropertiesString := ps. methodSource := s ]]]
		methodDefInLibrary: [ :libraryIndex :position |
			 'code string from library index (en realidad byes utf8!!)' readStreamDo: [ :sourceStream | "stream string sobre utf8 bytes?"
				CodeHistory methodPreamblePropertiesAndSourceFrom: sourceStream at: position into: [ :pr :ps :s |
					preamble := pr. methodPropertiesString := ps. methodSource := s ]]]
		methodRemoval: [
			methodRemovalBlock value.
			^self ].

	tokens := nil.
	(preamble notNil and: [ preamble includesSubString: 'methodsFor:']) ifTrue: [
		tokens := Scanner new scanTokens: preamble.
		authorAndStampAsSaved := CompiledMethod stampFrom: tokens.
		methodCategory := CompiledMethod categoryFrom: tokens ].
	methodDefinitionBlock value: methodSource value: methodCategory value: authorAndStampAsSaved value: methodPropertiesString.

	tokens ifNotNil: [
		priorHistoryPointer := (CompiledMethod priorReferenceFrom: tokens) ifNil: [ 0 ].
		priorHistoryPointer = 0 ifFalse: [
			priorHistoryPointer := priorHistoryPointer + 16rFC000000 - 16r1000000.
			priorRefBlock value: priorHistoryPointer ]].! !

