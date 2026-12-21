'From Cuis7.11 [latest update: #8445] on 16 December 2026 at 12:59:38 pm'!

!CodeHistory methodsFor: 'services' stamp: 'jmv 16/Dec/2026, 3:57:14 pm (UTC)'!
methodSourceAndMetadataFor: methodHistoryPointer intoMethodDefinition: methodDefinitionBlock
	"Always evaluate just either methodDefinitionBlock or methodRemovalBlock. Never both, never none."

	| preamble methodPropertiesString methodSource tokens methodCategory authorAndStampAsSaved |
	methodSource := nil.
	methodCategory := nil.
	authorAndStampAsSaved := ''.
	methodPropertiesString := ''.
	
	methodHistoryPointer = 0 ifTrue: [
		"historyPointer holds no information. It is still a method definition."
		^methodDefinitionBlock value: methodSource value: methodCategory value: authorAndStampAsSaved value: methodPropertiesString ].
	
	preamble := nil.
	self
		indexAndPositionFrom: methodHistoryPointer
		intoSourcesFiles: [ :fileIndex :position |
			 (SourceFiles at: fileIndex) name asFullFileEntry readStreamDo: [ :sourceStream |
				CodeHistory methodPreamblePropertiesAndSourceFrom: sourceStream at: position into: [ :pr :ps :s |
					preamble := pr. methodPropertiesString := ps. methodSource := s ]]]
		methodDefInLibrary: [ :libraryIndex :position |
			Smalltalk at: #SmalltalkLibrary ifPresent: [ :slClass |
				(slClass installedLibraries at: libraryIndex) sourceCodeBytes ifNotNil: [ :bytes |
					CodeHistory methodPreamblePropertiesAndSourceFrom: (Utf8EncodedReadStream on: bytes) at: position into: [ :pr :ps :s |
						preamble := pr. methodPropertiesString := ps. methodSource := s ]]]]
		methodRemoval: [
			^self ].

	(preamble notNil and: [ preamble includesSubString: 'methodsFor:']) ifTrue: [
		tokens := Scanner new scanTokens: preamble.
		authorAndStampAsSaved := CompiledMethod stampFrom: tokens.
		methodCategory := CompiledMethod categoryFrom: tokens ].
	methodDefinitionBlock value: methodSource value: methodCategory value: authorAndStampAsSaved value: methodPropertiesString.! !


!CompiledMethod methodsFor: 'source code management' stamp: 'jmv 16/Dec/2026, 3:58:32 pm (UTC)'!
sourceOrDecompiled
	"Answer source code.
	If not available, answer decompiled code.
	(Object compiledMethodAt: #printString) sourceOrDecompiled
	"

	CodeHistory current
		methodSourceAndMetadataFor: self historyPointer
		intoMethodDefinition: [ :methodSource :methodCategory :authorAndStampAsSaved :methodPropertiesString |
			^ methodSource ifNil: [ self decompileString ]].! !

!CompiledMethod methodsFor: 'time stamp' stamp: 'jmv 16/Dec/2026, 3:58:45 pm (UTC)'!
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
			^ authorAndStampAsSaved ].! !

!CompiledMethod methodsFor: 'time stamp' stamp: 'jmv 16/Dec/2026, 3:58:42 pm (UTC)'!
categoryAsSaved
	"Answer the authoring time-stamp for the given method, retrieved from the sources or changes file.
	Answer the empty string if no time stamp is available.
	(Object compiledMethodAt: #printString) categoryAsSaved
	"

	CodeHistory current
		methodSourceAndMetadataFor: self historyPointer
		intoMethodDefinition: [ :methodSource :methodCategory :authorAndStampAsSaved :methodPropertiesString |
			^ methodCategory ].! !

