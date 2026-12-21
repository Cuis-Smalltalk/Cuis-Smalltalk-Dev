'From Cuis7.11 [latest update: #8449] on 18 December 2026 at 1:58:46 pm'!

!CodeHistory methodsFor: 'add / update' stamp: 'jmv 18/Dec/2026, 3:43:44 pm (UTC)'!
addLibraryIndex: libraryIndex sourcePosition: sourcePos specIndex: specIndex prevItem: prevItem nextItem: nextItem

	count * 5 = itemsData size ifTrue: [
		itemsData := itemsData grownTo: count + (count // 10 max: 1000) * 5 ].

	itemsData at: count*5+1 put: libraryIndex.
	itemsData at: count*5+2 put: sourcePos.
	itemsData at: count*5+3 put: specIndex.
	itemsData at: count*5+4 put: prevItem.
	itemsData at: count*5+5 put: nextItem.
	count := count + 1.
	^count! !

!CodeHistory methodsFor: 'add / update' stamp: 'jmv 18/Dec/2026, 3:50:11 pm (UTC)'!
addMethodVersion: newMethod libraryIndex: libIndex sourcePosition: sourcePos specIndex: specIndex oldVersionOrNil: oldMethod
	"A new method (possibly a new version of oldMethod) is about to be installed.
		Maybe it was just saved to the .changes file. Or materialized from a Library.
		In any case it is about to be installed.
	Add it to CodeHistory.
	newMethod may be
		- entirely new (oldMethod is nil)
		- replacement for an existing method: oldMethod
		- re-addition of a previously existing and removed method (oldMethod is nil)
	Note: newMethod is still not installed, the old method, if existing is still installed."

	| newItem prevItem |
	
	"If re-added, take the entry for the removal. We don't have the old method, but its entry
	in CodeHistory was stored in removals. Retrieve it and remove it from removals."
	prevItem := oldMethod
		ifNotNil: [ oldMethod historyPointer ]
		ifNil: [ removals removeKey: newMethod asMethodReference ifAbsent: [0] ].
	
	"Add new entry to CodeHistory"
	newItem := self addLibraryIndex: libIndex sourcePosition: sourcePos specIndex: specIndex prevItem: prevItem nextItem: 0.

	"If method already in CodeHistory, update its previous entry to point to new entry as nextItem"
	(prevItem > 0 and: [
	prevItem < 16rFC000000]) ifTrue: [
		self at: prevItem updateNextItem: newItem ].

	"Make method point to the entry just added"
	newMethod historyPointer: newItem.! !

!CodeHistory methodsFor: 'querying' stamp: 'jmv 18/Dec/2026, 3:38:05 pm (UTC)'!
sourcePositionAt: index
	^itemsData at: index-1*5+2! !

!CodeHistory methodsFor: 'querying' stamp: 'jmv 18/Dec/2026, 3:42:01 pm (UTC)'!
specIndexAt: index
	^itemsData at: index-1*5+3! !


!CompiledMethod methodsFor: 'source code management' stamp: 'jmv 18/Dec/2026, 3:50:36 pm (UTC)'!
writeToChangesFile: sourceStr class: class category: catName withStamp: changeStamp oldMethodOrNil: existingMethod

	"Store the source code for the receiver on the external .changes file.
	If no sources are available, i.e., SourceFile is nil, do nothing.
	Store a 4-byte source code pointer at the method end."

	| fileIndex file position libIndex |

	Smalltalk userChangesAppendDo: [ :stream |
		self writeMethodPreambleTo: stream class: class category: catName withStamp: changeStamp.
		stream nextChunkPut: sourceStr.
		stream nextChunkPut: ' ' ].

	fileIndex := 2.
	(SourceFiles notNil and: [(file := SourceFiles at: fileIndex) notNil]) ifTrue: [
		file setToEnd.
		self writeMethodPreambleTo: file class: class category: catName withStamp: changeStamp.
		file padSpacesTo: SourceFiles pointerScaleForWriting.
		position := file position.
		file nextChunkPut: sourceStr asPlainString.
		file nextChunkPut: ' '.
		"If we are doing a FileIn, don't flush for each method.
		This is a performance optimization, to make file in of large chunks of code faster.
		It means that the source code and the time stamp (and rest of preamble) won't
		be available for reading until the file in finishes.
		This is usually not a problem."
		InMidstOfFileinNotification signal ifFalse: [file flush].
		
		libIndex := 16rFFFFFFFE . "Changes"
		CodeHistory current addMethodVersion: self libraryIndex: libIndex sourcePosition: position specIndex: 0 oldVersionOrNil: existingMethod.
		
		SourceFiles checkOKToAdd: sourceStr size at: position in: fileIndex ].! !


!MethodVersionsBrowser methodsFor: 'init & update' stamp: 'jmv 18/Dec/2026, 3:57:50 pm (UTC)'!
addMethodVersionFromLibraryIndex: libraryIndex position: sourcePosition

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
					CodeHistory methodPreamblePropertiesAndSourceFrom: (Utf8EncodedReadStream on: bytes) at: sourcePosition into: [ :preamble :methodPropertiesString :methodSource |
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

!MethodVersionsBrowser methodsFor: 'init & update' stamp: 'jmv 18/Dec/2026, 3:56:33 pm (UTC)'!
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
			methodDefInLibrary: [ :libraryIndex :sourcePosition |
				self addMethodVersionFromLibraryIndex: libraryIndex position: sourcePosition ]
			methodRemoval: [ :libraryIndex |
				self addMethodRemovalFromLibraryIndex: libraryIndex ].
		
		CodeHistory current
			previousAndNextFrom: historyPointer
			into: [ :p :n | historyPointer := p ]].! !


!CodeHistory methodsFor: 'add / update' stamp: 'jmv 18/Dec/2026, 3:44:40 pm (UTC)'!
addMethodRemoval: oldMethod
	"oldMethod is about to be removed. Add an entry to the CodeHistory."

	| newItem prevItem libIndex posIndex |
	
	"Add en entry in CodeHistory for the removal"
	libIndex := 16rFFFFFFFE . "Changes, because interactive by user. See senders."
	posIndex := 16rFFFFFFFF.
	prevItem := oldMethod historyPointer.
	newItem := self addLibraryIndex: libIndex sourcePosition: posIndex specIndex: 0 prevItem: prevItem nextItem: 0.

	"If oldMethod was already in CodeHistory, update its previous entry"
	(prevItem > 0 and: [
	prevItem < 16rFC000000]) ifTrue: [
		self at: prevItem updateNextItem: newItem ].

	"Store the new item in removals.
	This will let us keep the chain of items in case the method is added again."
	removals at: oldMethod asMethodReference put: newItem.! !

!CodeHistory methodsFor: 'services' stamp: 'jmv 18/Dec/2026, 3:55:42 pm (UTC)'!
indexAndPositionFrom: methodHistoryPointer methodDefInSourcesFiles: methodDefInSourcesFilesBlock
	methodDefInLibrary: methodDefInLibraryBlock methodRemoval: methodRemovalBlock

	| libraryIndex fileIndex sourcePosition |
	methodHistoryPointer < 16rFC000000
		ifTrue: [ 
			"historyPointer is an entry in CodeHistory"
			
			libraryIndex := self libraryIndexAt: methodHistoryPointer.
			sourcePosition := self sourcePositionAt: methodHistoryPointer.
			sourcePosition = 16rFFFFFFFF ifTrue: [
				^methodRemovalBlock value: libraryIndex ].
			libraryIndex < 16rFFFFFFFE ifTrue: [
				^methodDefInLibraryBlock value: libraryIndex value: sourcePosition ].

			"CodeHistory entry points to .sources or .changes"
			fileIndex := 1. "16rFFFFFFFF : Sources"
			"Maybe at some point no CompiledMethod will point to .changes. Only CodeHistory and .sources"
			libraryIndex = 16rFFFFFFFE ifTrue: [ fileIndex := 2 ]. "Changes" ]

		ifFalse: [
			"historyPointer encodes (.sources or .changes) + position"
			fileIndex := CodeHistory fileIndexFromHistoryPointer: methodHistoryPointer.
			sourcePosition := CodeHistory filePositionFromHistoryPointer: methodHistoryPointer ].

	^methodDefInSourcesFilesBlock value: fileIndex value: sourcePosition! !

!CodeHistory methodsFor: 'services' stamp: 'jmv 18/Dec/2026, 3:56:40 pm (UTC)'!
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
		methodDefInSourcesFiles: [ :fileIndex :sourcePosition |
			 (SourceFiles at: fileIndex) name asFullFileEntry readStreamDo: [ :sourceStream |
				CodeHistory methodPreamblePropertiesAndSourceFrom: sourceStream at: sourcePosition into: [ :pr :ps :s |
					preamble := pr. methodPropertiesString := ps. methodSource := s ]]]
		methodDefInLibrary: [ :libraryIndex :sourcePosition |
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


!CodeHistory class methodsFor: 'services' stamp: 'jmv 18/Dec/2026, 3:56:54 pm (UTC)'!
methodPreamblePropertiesAndSourceFrom: sourceStream at: sourcePosition into: aBlock

	| preamble methodPropertiesString methodSource |

	"Read source"
	sourceStream position: sourcePosition.
	methodSource := sourceStream nextChunk withCuisLineEndings.
	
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

!methodRemoval: CodeHistory #positionIndexAt: stamp: 'jmv 18/Dec/2026, 4:51:46 pm (UTC)'!
CodeHistory removeSelector: #positionIndexAt:!
!methodRemoval: CodeHistory #addMethodVersion:libraryIndex:positionIndex:oldVersionOrNil: stamp: 'jmv 18/Dec/2026, 4:54:24 pm (UTC)'!
CodeHistory removeSelector: #addMethodVersion:libraryIndex:positionIndex:oldVersionOrNil:!
!methodRemoval: CodeHistory #addLibraryIndex:positionIndex:prevItem:nextItem: stamp: 'jmv 18/Dec/2026, 4:54:39 pm (UTC)'!
CodeHistory removeSelector: #addLibraryIndex:positionIndex:prevItem:nextItem:!
