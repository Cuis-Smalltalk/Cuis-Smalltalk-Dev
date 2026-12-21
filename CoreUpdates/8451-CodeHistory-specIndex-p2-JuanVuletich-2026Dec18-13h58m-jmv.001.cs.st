'From Cuis7.11 [latest update: #8449] on 18 December 2026 at 2:20:54 pm'!

!MethodVersionsBrowser methodsFor: 'init & update' stamp: 'jmv 18/Dec/2026, 4:05:31 pm (UTC)'!
addMethodVersionFromLibraryIndex: libraryIndex sourcePosition: sourcePosition specIndex: specIndex

	sourcePosition = 0
		ifTrue: [
			| authorAndStampLocalTZ text |
			"If there is no source and the following are not available, they will be '' and nil."
			authorAndStampLocalTZ := '--No timestamp or author--'.
			text := authorAndStampLocalTZ , ' ' , classOfMethod name, ' ', selectorOfMethod.
			text := text, ' [', libraryIndex printString, ']'.
			self addItem:
					(MethodDefinitionChange new
						class: classOfMethod theNonMetaClass name
						category: (classOfMethod whichCategoryIncludesSelector: selectorOfMethod)
						meta: classOfMethod isMeta
						stamp: authorAndStampLocalTZ
						properties: #()
						selector: selectorOfMethod
						string: '"No source code"')
				text: text ]
		ifFalse: [
			Smalltalk at: #SmalltalkLibrary ifPresent: [ :slClass |
				(slClass installedLibraries at: libraryIndex) sourceCodeBytes ifNotNil: [ :bytes |
					CodeHistory methodPreamblePropertiesAndSourceFrom: (Utf8EncodedReadStream on: bytes) at: sourcePosition
							into: [ :preamble :methodPropertiesString :methodSource |
						| tokens methodCategory authorAndStampAsSaved authorAndStampLocalTZ methodProperties text |
						tokens := Scanner new scanTokens: preamble.
						methodCategory := CompiledMethod categoryFrom: tokens.
						authorAndStampAsSaved := CompiledMethod stampFrom: tokens.
						"If there is no source and the following are not available, they will be '' and nil."
						authorAndStampLocalTZ := CompiledMethod authorAndStampLocalTZ: authorAndStampAsSaved.
						authorAndStampLocalTZ ifEmpty: [ authorAndStampLocalTZ := '--No timestamp or author--' ].
						methodProperties := Compiler evaluate: methodPropertiesString.
						text := authorAndStampLocalTZ , ' ' , classOfMethod name, ' ', selectorOfMethod
								, (methodProperties ifNil: [''] ifNotNil: [' [methodProperties: ', methodPropertiesString, '] ']).
						text := text, ' [', libraryIndex printString, ']'.
						self addItem:
								(MethodDefinitionChange new
									class: classOfMethod theNonMetaClass name
									category: (classOfMethod whichCategoryIncludesSelector: selectorOfMethod)
									meta: classOfMethod isMeta
									stamp: authorAndStampLocalTZ
									properties: (methodProperties ifNil: [#()])
									selector: selectorOfMethod
									string: methodSource)
							text: text ]]]].! !


!MethodVersionsBrowser methodsFor: 'init & update' stamp: 'jmv 18/Dec/2026, 4:05:08 pm (UTC)'!
scanVersionsOf: method

	| historyPointer |
	selectorOfMethod := method selector.
	currentCompiledMethod := method.
	classOfMethod := method methodClass.
	changeList := OrderedCollection new.
	list := OrderedCollection new.
	listIndex := 0.

	historyPointer := method historyPointer.
	[ historyPointer = 0 ] whileFalse: [
		
		CodeHistory current
			indexAndPositionFrom: historyPointer
			methodDefInSourcesFiles: [ :fileIndex :sourcePosition |
				self addMethodVersionFromSourceFileIndex: fileIndex position: sourcePosition ]
			methodDefInLibrary: [ :libraryIndex :sourcePosition :specIndex |
				self addMethodVersionFromLibraryIndex: libraryIndex sourcePosition: sourcePosition specIndex: specIndex ]
			methodRemoval: [ :libraryIndex |
				self addMethodRemovalFromLibraryIndex: libraryIndex ].
		
		CodeHistory current
			previousAndNextFrom: historyPointer
			into: [ :p :n | historyPointer := p ]].! !


!CodeHistory methodsFor: 'services' stamp: 'jmv 18/Dec/2026, 4:03:06 pm (UTC)'!
indexAndPositionFrom: methodHistoryPointer methodDefInSourcesFiles: methodDefInSourcesFilesBlock
	methodDefInLibrary: methodDefInLibraryBlock methodRemoval: methodRemovalBlock

	| libraryIndex fileIndex sourcePosition specIndex |
	methodHistoryPointer < 16rFC000000
		ifTrue: [ 
			"historyPointer is an entry in CodeHistory"
			
			libraryIndex := self libraryIndexAt: methodHistoryPointer.
			sourcePosition := self sourcePositionAt: methodHistoryPointer.
			sourcePosition = 16rFFFFFFFF ifTrue: [
				^methodRemovalBlock value: libraryIndex ].
			libraryIndex < 16rFFFFFFFE ifTrue: [
				specIndex := self specIndexAt: methodHistoryPointer.
				^methodDefInLibraryBlock value: libraryIndex value: sourcePosition value: specIndex ].

			"CodeHistory entry points to .sources or .changes"
			fileIndex := 1. "16rFFFFFFFF : Sources"
			"Maybe at some point no CompiledMethod will point to .changes. Only CodeHistory and .sources"
			libraryIndex = 16rFFFFFFFE ifTrue: [ fileIndex := 2 ]. "Changes" ]

		ifFalse: [
			"historyPointer encodes (.sources or .changes) + position"
			fileIndex := CodeHistory fileIndexFromHistoryPointer: methodHistoryPointer.
			sourcePosition := CodeHistory filePositionFromHistoryPointer: methodHistoryPointer ].

	^methodDefInSourcesFilesBlock value: fileIndex value: sourcePosition! !

!CodeHistory methodsFor: 'services' stamp: 'jmv 18/Dec/2026, 5:19:10 pm (UTC)'!
methodSourceAndMetadataFor: methodHistoryPointer intoMethodDefinition: methodDefinitionBlock
	"Evaluate methodDefinitionBlock with source and metadata from .sources, .changes or installed library.
	Use default values (nil, nil, '', '') for methods from a library that doesn't include source code."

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
		methodDefInSourcesFiles: [ :fileIndex :sourcePosition |
			 (SourceFiles at: fileIndex) name asFullFileEntry readStreamDo: [ :sourceStream |
				CodeHistory methodPreamblePropertiesAndSourceFrom: sourceStream at: sourcePosition into: [ :pr :ps :s |
					preamble := pr. methodPropertiesString := ps. methodSource := s ]]]
		methodDefInLibrary: [ :libraryIndex :sourcePosition :specIndex |
			sourcePosition = 0 ifFalse: [
				Smalltalk at: #SmalltalkLibrary ifPresent: [ :slClass |
					(slClass installedLibraries at: libraryIndex) sourceCodeBytes ifNotNil: [ :bytes |
						CodeHistory methodPreamblePropertiesAndSourceFrom: (Utf8EncodedReadStream on: bytes) at: sourcePosition into: [ :pr :ps :s |
							preamble := pr. methodPropertiesString := ps. methodSource := s ]]]]]
		methodRemoval: [
			^self ].

	(preamble notNil and: [ preamble includesSubString: 'methodsFor:']) ifTrue: [
		tokens := Scanner new scanTokens: preamble.
		authorAndStampAsSaved := CompiledMethod stampFrom: tokens.
		methodCategory := CompiledMethod categoryFrom: tokens ].
	methodDefinitionBlock value: methodSource value: methodCategory value: authorAndStampAsSaved value: methodPropertiesString.! !

!methodRemoval: MethodVersionsBrowser #addMethodVersionFromLibraryIndex:position: stamp: 'jmv 18/Dec/2026, 5:20:42 pm (UTC)'!
MethodVersionsBrowser removeSelector: #addMethodVersionFromLibraryIndex:position:!
