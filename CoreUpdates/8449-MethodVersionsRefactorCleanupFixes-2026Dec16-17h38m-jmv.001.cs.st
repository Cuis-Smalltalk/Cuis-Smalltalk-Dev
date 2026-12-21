'From Cuis7.11 [latest update: #8446] on 16 December 2026 at 5:45:31 pm'!

!CodeHistory commentStamp: 'jmv 16/Dec/2026, 5:52:20 pm (UTC)'!
Usually there's only one instance of me.

itemsData, count:
	A collection of entries holding a point in history of a CompiledMethod or ClassDefinition.
	libraryIndex:
		States who defined / removed the method or class, and where the method / class definition resides.
			16r00000000 : 	No Library. No Source.
			16rFFFFFFFF : 	Sources file
			16rFFFFFFFE : 	Changes file
			Any other : 		Library number in Library Registry
	positionIndex: 
		Position of source code.
			16r00000000 :	No Source (usually libraryIndex is defined, but doesn't include source)
			16rFFFFFFFF : 	This is actually a method /class removal, not a definition
			Any other : 		Position of Source Code chunk
	prevItem:
		Index of previous entry for this Method or Class. 0 if none.
	nextItem:
		Index of next entry for this Method or Class. 0 if none.

removals:
	A Dictionary with keys:
		MethodReference
	The value is the index to the item for the removal.

Existing methods have a #historyPointer that point to the item of their definition (source code). But deleted methods can't. removals is used for finding the removal (chained to the previous definition) when re-adding a removed method.!


!MethodVersionsBrowser methodsFor: 'accessing' stamp: 'jmv 16/Dec/2026, 7:02:37 pm (UTC)'!
changeList
	^ changeList! !

!MethodVersionsBrowser methodsFor: 'init & update' stamp: 'jmv 16/Dec/2026, 6:50:52 pm (UTC)'!
addMethodRemovalFromLibraryIndex: libraryIndex

	| text |
	text := '---------- method removal: ', classOfMethod name, ' ', selectorOfMethod.
	self addItem: (MethodDeletionChange new methodReference:
							(MethodReference class: classOfMethod selector: selectorOfMethod))
		text: text.! !

!MethodVersionsBrowser methodsFor: 'init & update' stamp: 'jmv 16/Dec/2026, 6:56:43 pm (UTC)'!
addMethodVersionFromLibraryIndex: libraryIndex position: position

	position = 0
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
					CodeHistory methodPreamblePropertiesAndSourceFrom: (Utf8EncodedReadStream on: bytes) at: position into: [ :preamble :methodPropertiesString :methodSource |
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

!MethodVersionsBrowser methodsFor: 'init & update' stamp: 'jmv 16/Dec/2026, 7:15:21 pm (UTC)'!
addMethodVersionFromSourceFileIndex: fileIndex position: position

	 (SourceFiles at: fileIndex) name asFullFileEntry readStreamDo: [ :sourceStream |
		CodeHistory methodPreamblePropertiesAndSourceFrom: sourceStream at: position into: [ :preamble :methodPropertiesString :methodSource |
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
				text: text ]]! !

!MethodVersionsBrowser methodsFor: 'init & update' stamp: 'jmv 16/Dec/2026, 7:16:26 pm (UTC)'!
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
			methodDefInSourcesFiles: [ :fileIndex :position |
				self addMethodVersionFromSourceFileIndex: fileIndex position: position ]
			methodDefInLibrary: [ :libraryIndex :position |
				self addMethodVersionFromLibraryIndex: libraryIndex position: position ]
			methodRemoval: [ :libraryIndex |
				self addMethodRemovalFromLibraryIndex: libraryIndex ].
		
		CodeHistory current
			previousAndNextFrom: historyPointer
			into: [ :p :n | historyPointer := p ]].! !


!MethodVersionsBrowserWindow class methodsFor: 'services' stamp: 'jmv 16/Dec/2026, 7:04:44 pm (UTC)'!
browseVersionsOf: method
	| browser |

	browser := MethodVersionsBrowser new.
	(browser scanVersionsOf: method )
		ifNil: [ self inform: 'No versions available'. ^nil ].
	browser toggleListIndex: 1.
	MethodVersionsBrowserWindow open: browser label: 'Recent versions of ', method selector.
	^browser! !


!CodeHistory methodsFor: 'services' stamp: 'jmv 16/Dec/2026, 7:16:15 pm (UTC)'!
indexAndPositionFrom: methodHistoryPointer methodDefInSourcesFiles: methodDefInSourcesFilesBlock
	methodDefInLibrary: methodDefInLibraryBlock methodRemoval: methodRemovalBlock

	| libraryIndex fileIndex position |
	methodHistoryPointer < 16rFC000000
		ifTrue: [ 
			"historyPointer is an entry in CodeHistory"
			
			libraryIndex := self libraryIndexAt: methodHistoryPointer.
			position := self positionIndexAt: methodHistoryPointer.
			position = 16rFFFFFFFF ifTrue: [
				^methodRemovalBlock value: libraryIndex ].
			libraryIndex < 16rFFFFFFFE ifTrue: [
				^methodDefInLibraryBlock value: libraryIndex value: position ].

			"CodeHistory entry points to .sources or .changes"
			fileIndex := 1. "16rFFFFFFFF : Sources"
			"Maybe at some point no CompiledMethod will point to .changes. Only CodeHistory and .sources"
			libraryIndex = 16rFFFFFFFE ifTrue: [ fileIndex := 2 ]. "Changes" ]

		ifFalse: [
			"historyPointer encodes (.sources or .changes) + position"
			fileIndex := CodeHistory fileIndexFromHistoryPointer: methodHistoryPointer.
			position := CodeHistory filePositionFromHistoryPointer: methodHistoryPointer ].

	^methodDefInSourcesFilesBlock value: fileIndex value: position! !


!ClassDescription methodsFor: 'accessing method dictionary' stamp: 'jmv 16/Dec/2026, 7:03:20 pm (UTC)'!
recordedChangesForSelector: selector
	"Return a list of ChangeListElementss for all versions of the method at selector. Source code can be retrieved by sending string to any one.  Return nil if the method is absent."

	| aList |
	aList := MethodVersionsBrowser new
			scanVersionsOf: (self compiledMethodAt: selector ifAbsent: [^ nil]).
	^ aList ifNotNil: [aList changeList]! !


!ChangeList methodsFor: 'accessing' stamp: 'jmv 16/Dec/2026, 7:11:31 pm (UTC)'!
currentCompiledMethod
	"Actually, the CompiledMethod installed in the system that correspond to current selection"
	| selector |
	selector := self selectedMessageName.
	(selector isNil or: [ MethodSet isPseudoSelector: selector ]) ifTrue: [
		^nil ].
	^self selectedClassOrMetaClass compiledMethodAt: selector ifAbsent: []! !


!MethodVersionsBrowser methodsFor: 'init & update' stamp: 'jmv 16/Dec/2026, 7:04:04 pm (UTC)'!
reformulateList
	| aMethod |
	"Some uncertainty about how to deal with lost methods here"
	aMethod := classOfMethod compiledMethodAt: selectorOfMethod ifAbsent: [^ self].
	self scanVersionsOf: aMethod.
	self changed: #list. "for benefit of mvc"
	changeList notEmpty ifTrue: [
		listIndex := 1 ].
	self changed: #listIndex.
	self acceptedContentsChanged.! !


!CodeWindow methodsFor: 'menu commands' stamp: 'jmv 16/Dec/2026, 7:04:55 pm (UTC)'!
browseVersions
	"Create and schedule a Versions Browser, showing all versions of the 
	currently selected message. Answer the browser or nil."
	| method class |
	model selectedMessageName isNil ifTrue: [
		^self.
		"^ VersionsBrowserWindow
			browseCommentOf: model selectedClass" ].
	method := model currentCompiledMethod.
	"because maybe the method has been removed --- unhelpful"
	method isNil ifTrue: [^self].
	class := method methodClass.
	"Use the current version if it was updated elsewhere."
	method := class compiledMethodAt: method selector.
	^ MethodVersionsBrowserWindow 
		browseVersionsOf: method! !


!CodeFileBrowserWindow methodsFor: 'menu commands' stamp: 'jmv 16/Dec/2026, 7:05:14 pm (UTC)'!
browseVersions
	"Create and schedule a message set browser on all versions of the 
	currently selected message selector."
	| class selector |
	(selector := model selectedMessageName) ifNotNil: [
		class := model selectedClassOrMetaClass.
		(class exists and: [class realClass includesSelector: selector]) ifTrue: [
			MethodVersionsBrowserWindow
				browseVersionsOf: (class realClass compiledMethodAt: selector)]]! !


!ChangeListWindow methodsFor: 'menu commands' stamp: 'jmv 16/Dec/2026, 7:13:35 pm (UTC)'!
browseVersions

	| method class browser |
	method := model currentCompiledMethod.
	method isNil ifTrue: [
		^ self inform: 'selected method does not have in-memory counterparts' ].
	class := method methodClass.
	browser := MethodVersionsBrowserWindow
		browseVersionsOf: method.
	^browser! !


!ChangeSorterWindow methodsFor: 'menu commands' stamp: 'jmv 16/Dec/2026, 7:05:29 pm (UTC)'!
browseVersions
	"Create and schedule a changelist browser on the versions of the 
	selected message."
	| class selector method category pair |

	(selector := model selectedMessageName) ifNil: [^ self].
	class := model selectedClassOrMetaClass.
	(class includesSelector: selector)
		ifTrue: [
			method := class compiledMethodAt: selector.
			category := class whichCategoryIncludesSelector: selector ]
		ifFalse: [
			pair := model methodInfoFromRemoval: {class name. selector}.
			pair ifNil: [^ nil].
			method := CompiledMethod toReturnSelf historyPointer: pair first.
			category := pair last ].
	MethodVersionsBrowserWindow
		browseVersionsOf: method.! !


!CodeHistory methodsFor: 'services' stamp: 'jmv 16/Dec/2026, 8:44:03 pm (UTC)'!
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
		methodDefInSourcesFiles: [ :fileIndex :position |
			 (SourceFiles at: fileIndex) name asFullFileEntry readStreamDo: [ :sourceStream |
				CodeHistory methodPreamblePropertiesAndSourceFrom: sourceStream at: position into: [ :pr :ps :s |
					preamble := pr. methodPropertiesString := ps. methodSource := s ]]]
		methodDefInLibrary: [ :libraryIndex :position |
			position = 0 ifFalse: [
				Smalltalk at: #SmalltalkLibrary ifPresent: [ :slClass |
					(slClass installedLibraries at: libraryIndex) sourceCodeBytes ifNotNil: [ :bytes |
						CodeHistory methodPreamblePropertiesAndSourceFrom: (Utf8EncodedReadStream on: bytes) at: position into: [ :pr :ps :s |
							preamble := pr. methodPropertiesString := ps. methodSource := s ]]]]]
		methodRemoval: [
			^self ].

	(preamble notNil and: [ preamble includesSubString: 'methodsFor:']) ifTrue: [
		tokens := Scanner new scanTokens: preamble.
		authorAndStampAsSaved := CompiledMethod stampFrom: tokens.
		methodCategory := CompiledMethod categoryFrom: tokens ].
	methodDefinitionBlock value: methodSource value: methodCategory value: authorAndStampAsSaved value: methodPropertiesString.! !


!Utilities class methodsFor: 'summer97 additions' stamp: 'jmv 16/Dec/2026, 7:08:24 pm (UTC)'!
browseVersionsForClass: aClass selector: aSelector
	"
	Utilities browseVersionsForClass: Morph selector: #actionMap
	Utilities browseVersionsForClass: Morph class selector: #clearIds
	"
	MethodVersionsBrowserWindow
		browseVersionsOf: (aClass compiledMethodAt: aSelector).! !

!methodRemoval: CodeHistory #methodSourceAndMetadataFor:intoMethodDefinition:methodRemoval: stamp: 'jmv 16/Dec/2026, 8:42:17 pm (UTC)'!
CodeHistory removeSelector: #methodSourceAndMetadataFor:intoMethodDefinition:methodRemoval:!
!methodRemoval: CodeHistory #indexAndPositionFrom:intoSourcesFiles:methodDefInLibrary:methodRemoval: stamp: 'jmv 16/Dec/2026, 8:42:17 pm (UTC)'!
CodeHistory removeSelector: #indexAndPositionFrom:intoSourcesFiles:methodDefInLibrary:methodRemoval:!
!methodRemoval: MethodVersionsBrowserWindow class #browseVersionsOf:class:meta:category:selector: stamp: 'jmv 16/Dec/2026, 8:41:51 pm (UTC)'!
MethodVersionsBrowserWindow class removeSelector: #browseVersionsOf:class:meta:category:selector:!
!methodRemoval: MethodVersionsBrowser #scanVersionsOf:class:meta:category:selector: stamp: 'jmv 16/Dec/2026, 8:42:01 pm (UTC)'!
MethodVersionsBrowser removeSelector: #scanVersionsOf:class:meta:category:selector:!
