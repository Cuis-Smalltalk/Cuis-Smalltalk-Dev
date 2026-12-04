'From Cuis7.9 [latest update: #8425] on 4 December 2026 at 11:31:35 am'!

!CodeHistory methodsFor: 'services' stamp: 'jmv 4/Dec/2026, 2:30:45 pm (UTC)'!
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

