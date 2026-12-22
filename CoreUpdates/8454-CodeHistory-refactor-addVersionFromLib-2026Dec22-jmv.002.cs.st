'From Cuis7.11 [latest update: #8452] on 22 December 2026 at 2:04:30 pm'!

!CodeHistory methodsFor: 'services' stamp: 'jmv 22/Dec/2026, 4:57:50 pm (UTC)'!
methodSource: aBoolean andMetadataFor: methodHistoryPointer intoMethodDefinition: methodDefinitionBlock
	"Evaluate methodDefinitionBlock with source and metadata from .sources, .changes or installed library.
	Use default values (nil, nil, '', '') for methods from a library that doesn't include source code.
	Read source only if aBoolean"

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
				CodeHistory methodPreamblePropertiesAndSource: aBoolean
					from: sourceStream at: sourcePosition
					into: [ :pr :ps :s |
						preamble := pr. methodPropertiesString := ps. methodSource := s ]]]
		methodDefInLibrary: [ :libraryIndex :sourcePosition :specIndex |
			sourcePosition = 0 ifFalse: [
				Smalltalk at: #SmalltalkLibrary ifPresent: [ :slClass |
					(slClass installedLibraries at: libraryIndex) sourceCodeBytes ifNotNil: [ :bytes |
						CodeHistory methodPreamblePropertiesAndSource: aBoolean
							from: (Utf8EncodedReadStream on: bytes) at: sourcePosition
							into: [ :pr :ps :s |
								preamble := pr. methodPropertiesString := ps. methodSource := s ]]]]]
		methodRemoval: [
			^self ].

	(preamble notNil and: [ preamble includesSubString: 'methodsFor:']) ifTrue: [
		tokens := Scanner new scanTokens: preamble.
		authorAndStampAsSaved := CompiledMethod stampFrom: tokens.
		methodCategory := CompiledMethod categoryFrom: tokens ].
	methodDefinitionBlock value: methodSource value: methodCategory value: authorAndStampAsSaved value: methodPropertiesString.! !


!CodeHistory class methodsFor: 'services' stamp: 'jmv 21/Dec/2026, 6:49:19 pm (UTC)'!
methodPreamblePropertiesAndSource: aBoolean from: sourceStream at: sourcePosition into: aBlock
	"Read source only if aBoolean"
	| preamble methodPropertiesString methodSource |

	"Read source"
	sourceStream position: sourcePosition.
	methodSource := aBoolean ifTrue: [sourceStream nextChunk withCuisLineEndings].
	
	"Point to source. Find Preamble"
	sourceStream position: sourcePosition.
	sourceStream backChunk. "Skip back blank space filler."

	"Get preamble (and Method Properties if present)"
	methodPropertiesString := ''.
	preamble := sourceStream backChunk.
	(preamble beginsWith: 'methodProperties:') ifTrue: [
		methodPropertiesString := (preamble copyFrom: 1 + 'methodProperties:' size to: preamble size).
		sourceStream backChunk. "Skip back blank space."
		preamble := sourceStream backChunk ].
	
	aBlock value: preamble value: methodPropertiesString value: methodSource.! !


!CompiledMethod methodsFor: 'source code management' stamp: 'jmv 21/Dec/2026, 6:59:51 pm (UTC)'!
sourceOrDecompiled
	"Answer source code.
	If not available, answer decompiled code.
	(Object compiledMethodAt: #printString) sourceOrDecompiled
	"

	CodeHistory current
		methodSource: true
		andMetadataFor: self historyPointer
		intoMethodDefinition: [ :methodSource :methodCategory :authorAndStampAsSaved :methodPropertiesString |
			^ methodSource ifNil: [ self decompileString ]].! !

!CompiledMethod methodsFor: 'time stamp' stamp: 'jmv 21/Dec/2026, 6:59:34 pm (UTC)'!
authorAndStampAsSaved
	"Answer the authoring time-stamp for the given method, retrieved from the sources or changes file.
	Answer the empty string if no time stamp is available.
	(Object compiledMethodAt: #printString) authorAndStampAsSaved
	(Object compiledMethodAt: #printString) authorAndStampLocalTZ
	(Object compiledMethodAt: #printString) authorAndStampUTC
	"

	CodeHistory current
		methodSource: false
		andMetadataFor: self historyPointer
		intoMethodDefinition: [ :methodSource :methodCategory :authorAndStampAsSaved :methodPropertiesString |
			^ authorAndStampAsSaved ].! !

!CompiledMethod methodsFor: 'time stamp' stamp: 'jmv 21/Dec/2026, 7:00:19 pm (UTC)'!
categoryAsSaved
	"Answer the authoring time-stamp for the given method, retrieved from the sources or changes file.
	Answer the empty string if no time stamp is available.
	(Object compiledMethodAt: #printString) categoryAsSaved
	"

	CodeHistory current
		methodSource: false
		andMetadataFor: self historyPointer
		intoMethodDefinition: [ :methodSource :methodCategory :authorAndStampAsSaved :methodPropertiesString |
			^ methodCategory ].! !


!MethodVersionsBrowser methodsFor: 'init & update' stamp: 'jmv 22/Dec/2026, 4:58:02 pm (UTC)'!
addMethodVersionFromLibraryIndex: libraryIndex sourcePosition: sourcePosition specIndex: specIndex
	| text library sourceCodeBytes authorAndStampLocalTZ |
	Smalltalk at: #SmalltalkLibrary ifPresent: [ :slClass |
		library := slClass installedLibraries at: libraryIndex ].
	
	sourceCodeBytes := library sourceCodeBytes.
	(sourcePosition ~= 0 and: [ sourceCodeBytes notNil ])
		ifTrue: [
			"Build item text from metadata for method, as stored in an method preamble in the source code for the library."
			CodeHistory methodPreamblePropertiesAndSource: false
					from: (Utf8EncodedReadStream on: sourceCodeBytes) at: sourcePosition
					into: [ :preamble :methodPropertiesString :dummy |
						| tokens authorAndStampAsSaved |
						tokens := Scanner new scanTokens: preamble.
						authorAndStampAsSaved := CompiledMethod stampFrom: tokens.
						authorAndStampLocalTZ := CompiledMethod authorAndStampLocalTZ: authorAndStampAsSaved.
						authorAndStampLocalTZ ifEmpty: [ authorAndStampLocalTZ := '--No timestamp or author--' ].
						text := authorAndStampLocalTZ , ' ' , classOfMethod name, ' ', selectorOfMethod
								, (methodPropertiesString isEmpty ifTrue: [''] ifFalse: [' [methodProperties: ', methodPropertiesString, '] ']).]]
		ifFalse: [
			authorAndStampLocalTZ := '--No timestamp or author--'.
			text := authorAndStampLocalTZ , ' ' , classOfMethod name, ' ', selectorOfMethod ].
	text := text, ' [', libraryIndex printString, ']'.
	text := text, ' (', specIndex printString, ')'.
	text := text, (library methodSpecAt: specIndex) printString.
	
	Smalltalk at: #MethodDefFromLibrary ifPresent: [ :mdClass |
		self addItem:
			(mdClass new
				classOfMethod: classOfMethod selectorOfMethod: selectorOfMethod
				libraryIndex: libraryIndex specIndex: specIndex sourcePosition: sourcePosition)
			text: text ].! !

!MethodVersionsBrowser methodsFor: 'init & update' stamp: 'jmv 22/Dec/2026, 4:57:22 pm (UTC)'!
addMethodVersionFromSourceFileIndex: fileIndex position: position

	 (SourceFiles at: fileIndex) name asFullFileEntry readStreamDo: [ :sourceStream |
		CodeHistory methodPreamblePropertiesAndSource: true
			from: sourceStream at: position
			into: [ :preamble :methodPropertiesString :methodSource |
				| tokens methodCategory authorAndStampAsSaved authorAndStampLocalTZ methodProperties text |
				tokens := Scanner new scanTokens: preamble.
				methodCategory := CompiledMethod categoryFrom: tokens.
				authorAndStampAsSaved := CompiledMethod stampFrom: tokens.
				authorAndStampLocalTZ := CompiledMethod authorAndStampLocalTZ: authorAndStampAsSaved.
				authorAndStampLocalTZ ifEmpty: [ authorAndStampLocalTZ := '--No timestamp or author--' ].
				methodProperties := Compiler evaluate: methodPropertiesString. "Nil if not defined"
				text := authorAndStampLocalTZ , ' ' , classOfMethod name, ' ', selectorOfMethod
						, (methodProperties ifNil: [''] ifNotNil: [' [methodProperties: ', methodPropertiesString, '] ']).
				text := text, ' [0]'. 		"No Library"
				self addItem:
						(MethodDefinitionChange new
							class: classOfMethod theNonMetaClass name
							category: (classOfMethod whichCategoryIncludesSelector: selectorOfMethod)
							meta: classOfMethod isMeta
							stamp: authorAndStampLocalTZ
							properties: (methodProperties ifNil: [#()])
							selector: selectorOfMethod
							string: methodSource)
					text: text ]].! !

!methodRemoval: CodeHistory class #methodPreamblePropertiesAndSourceFrom:at:into: stamp: 'jmv 22/Dec/2026, 4:32:15 pm (UTC)'!
CodeHistory class removeSelector: #methodPreamblePropertiesAndSourceFrom:at:into:!
!methodRemoval: CodeHistory #methodSourceAndMetadataFor:intoMethodDefinition: stamp: 'jmv 22/Dec/2026, 4:31:04 pm (UTC)'!
CodeHistory removeSelector: #methodSourceAndMetadataFor:intoMethodDefinition:!
