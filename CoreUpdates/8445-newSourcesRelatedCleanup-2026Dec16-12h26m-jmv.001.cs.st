'From Cuis7.11 [latest update: #8442] on 16 December 2026 at 12:40:13 pm'!

!CodeHistory methodsFor: 'services' stamp: 'jmv 16/Dec/2026, 3:36:18 pm (UTC)'!
methodSourceAndMetadataFor: methodHistoryPointer intoMethodDefinition: methodDefinitionBlock methodRemoval: methodRemovalBlock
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
			methodRemovalBlock value.
			^self ].

	(preamble notNil and: [ preamble includesSubString: 'methodsFor:']) ifTrue: [
		tokens := Scanner new scanTokens: preamble.
		authorAndStampAsSaved := CompiledMethod stampFrom: tokens.
		methodCategory := CompiledMethod categoryFrom: tokens ].
	methodDefinitionBlock value: methodSource value: methodCategory value: authorAndStampAsSaved value: methodPropertiesString.! !


!ClassDescription methodsFor: 'fileIn/Out' stamp: 'jmv 16/Dec/2026, 3:26:57 pm (UTC)'!
commentStamp: changeStamp

	self organization commentStamp: changeStamp.

	^ ClassCommentReader new setClass: self
				category: #Comment
				changeStamp: changeStamp! !

!ClassDescription methodsFor: 'fileIn/Out' stamp: 'jmv 16/Dec/2026, 3:30:38 pm (UTC)'!
methodsFor: categoryName stamp: changeStamp
	"May appear in method preambles in chunk files. Therefore may be called during #fileIn.
	See #methods, #methodsFor:*, scanCategory:*"
	
	^ ClassCategoryReader new setClass: self
				category: categoryName asSymbol
				changeStamp: changeStamp

"Most importantly, return the new ClassCategoryReader, so a fileIn will let it seize control.  So method will be placed in the proper category.  See the transfer of control where PositionableStream createReaderAndFileIn: calls scanFrom:"! !


!CompiledMethod methodsFor: 'source code management' stamp: 'jmv 16/Dec/2026, 3:36:40 pm (UTC)'!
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
		methodRemoval: [].
		
	^answer ifNil: [ self decompileString ]! !

!CompiledMethod methodsFor: 'time stamp' stamp: 'jmv 16/Dec/2026, 3:36:30 pm (UTC)'!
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
		methodRemoval: [].! !

!CompiledMethod methodsFor: 'time stamp' stamp: 'jmv 16/Dec/2026, 3:36:34 pm (UTC)'!
categoryAsSaved
	"Answer the authoring time-stamp for the given method, retrieved from the sources or changes file.
	Answer the empty string if no time stamp is available.
	(Object compiledMethodAt: #printString) categoryAsSaved
	"

	CodeHistory current
		methodSourceAndMetadataFor: self historyPointer
		intoMethodDefinition: [ :methodSource :methodCategory :authorAndStampAsSaved :methodPropertiesString |
			^methodCategory ]
		methodRemoval: [].! !


!SystemDictionary methodsFor: 'shrinking' stamp: 'jmv 16/Dec/2026, 3:30:51 pm (UTC)'!
presumedSentMessages
	| sent |
	"
	In addition to those here, if it is desired to preserve some methods from deletion, see #nominallyUnsent:
	Smalltalk presumedSentMessages
	"

	"The following should be preserved for doIts, etc"
	sent := IdentitySet new.
	#( rehashWithoutBecome
		browseAllSelect:  lastRemoval
		vScrollBarValue: hScrollBarValue: 
		to: removeClassNamed:
		dragon: hilberts: mandala: web test3 factorial tinyBenchmarks benchFib
		newDepth: restoreAfter: zapAllMethods obsoleteClasses
		removeAllUnSentMessages abandonSources removeUnreferencedKeys
		zapOrganization condenseSources browseObsoleteReferences
		subclass:instanceVariableNames:classVariableNames:poolDictionaries:category:
		methodsFor:stamp: methodsFor:stamp: instanceVariableNames:
		startTimerEventLoop unusedClasses allClasses
		unimplemented
		reduceCuis
		variableSubclass:instanceVariableNames:classVariableNames:poolDictionaries:category:
		variableByteSubclass:instanceVariableNames:classVariableNames:poolDictionaries:category:
		variableWordSubclass:instanceVariableNames:classVariableNames:poolDictionaries:category:
		weakSubclass:instanceVariableNames:classVariableNames:poolDictionaries:category:
		printSpaceAnalysis:on:) do: [ :sel |
			sent add: sel].
	"The following may be sent by perform: in dispatchOnChar..."
	Editor withAllSubclassesDo: [ :c |
		c keyboardActions asSet do: [ :sel | sent add: sel ].
		c new defaultMenuSpec do: [ :spec |
			spec size >= 5 ifTrue: [
				spec fifth isSymbol ifTrue: [ sent add: spec fifth ]]]].
	#(beReadOnlyBinding beReadWriteBinding) do: [ :sel |
		sent add: sel].
	AppLauncher appSelector ifNotNil: [ :sel |
		sent add: sel ].
	^ sent! !


!MethodVersionsBrowser methodsFor: 'init & update' stamp: 'jmv 16/Dec/2026, 3:38:39 pm (UTC)'!
scanVersionsOf: method class: class meta: meta category: category selector: selector
	| historyPointer methodProperties authorAndStampLocalTZ |

	selectorOfMethod := selector.
	currentCompiledMethod := method.
	classOfMethod := meta ifTrue: [class class] ifFalse: [class].
	changeList := OrderedCollection new.
	list := OrderedCollection new.
	listIndex := 0.

	historyPointer := method historyPointer.
	[ historyPointer = 0 ] whileFalse: [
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
					text: '---------- method removal: ' , class name , (meta ifTrue: [' class '] ifFalse: [' ']) , selector ].
		CodeHistory current
			previousAndNextFrom: historyPointer
			into: [ :p :n | historyPointer := p ]].! !

!methodRemoval: CodeHistory #methodSourceAndMetadataFor:intoMethodDefinition:methodRemoval:priorReferenceInto: stamp: 'jmv 16/Dec/2026, 3:38:55 pm (UTC)'!
CodeHistory removeSelector: #methodSourceAndMetadataFor:intoMethodDefinition:methodRemoval:priorReferenceInto:!
!methodRemoval: CompiledMethod class #priorReferenceFrom: stamp: 'jmv 16/Dec/2026, 3:33:09 pm (UTC)'!
CompiledMethod class removeSelector: #priorReferenceFrom:!
!methodRemoval: ClassDescription #methodsFor:stamp:prior: stamp: 'jmv 16/Dec/2026, 3:30:54 pm (UTC)'!
ClassDescription removeSelector: #methodsFor:stamp:prior:!
!methodRemoval: ClassDescription #commentStamp:prior: stamp: 'jmv 16/Dec/2026, 3:27:00 pm (UTC)'!
ClassDescription removeSelector: #commentStamp:prior:!
"Postscript:
Leave the line above, and replace the rest of this comment by a useful one.
Executable statements should follow this comment, and should
be separated by periods, with no exclamation points (!!).
Be sure to put any further comments in double-quotes, like this one."
PreferenceSet installMiscPreferences.
Preferences removeUnused.
Smalltalk garbageCollect.!

