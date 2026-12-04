'From Cuis7.9 [latest update: #8426] on 4 December 2026 at 3:46:39 pm'!
!classDefinition: #SmalltalkCompleter category: #'Tools-Autocompletion'!
AutoCompleter subclass: #SmalltalkCompleter
	instanceVariableNames: 'parser selectorsClasses possibleInvalidSelectors canShowSelectorDocumentation possibleBinarySendRange allRanges currentRange keywordMessageBeingWritten writtenKeywords doubleKeystrokeMonitor '
	classVariableNames: 'AccessLock EntriesLimit Selectors '
	poolDictionaries: ''
	category: 'Tools-Autocompletion'!
!classDefinition: #DoubleKeystrokeMonitor category: #'Tools-Autocompletion'!
Object subclass: #DoubleKeystrokeMonitor
	instanceVariableNames: 'maxMillisBetweenKeystrokes lastKeystroke completed'
	classVariableNames: ''
	poolDictionaries: ''
	category: 'Tools-Autocompletion'!

!DoubleKeystrokeMonitor commentStamp: '<historical>'!
I monitor a key typed twice in a short time, what a double click is for a mouse button. I am told each keystroke as it is typed and I know whether the last one completed me, that is, whether it repeated the keystroke before it in time. A keystroke that completes me does not start another double keystroke, so a key typed three times in a row is a double keystroke followed by a single one.!

!classDefinition: #IncompleteKeywordMessage category: #'Tools-Autocompletion'!
Object subclass: #IncompleteKeywordMessage
	instanceVariableNames: 'sourceCode ranges keywordRanges'
	classVariableNames: ''
	poolDictionaries: ''
	category: 'Tools-Autocompletion'!

!IncompleteKeywordMessage commentStamp: '<historical>'!
I am the keyword message a programmer is in the middle of writing at the end of a piece of source code: its complete keywords, the keyword left incomplete where the code ends and the source code of its receiver. The autocompleter uses me to offer the selectors that continue it.!


!AutoCompleter methodsFor: 'entries' stamp: 'HAW 23/Nov/2026, 9:58:41 pm (UTC)'!
startOfTextToReplace

	^position - prefix size + 1! !


!SmalltalkCompleter methodsFor: 'entries' stamp: 'HAW 1/Dec/2026, 11:58:29 am (UTC)'!
computeEntriesOfIncompleteKeywordMessage

	| source contextClass specificModel keywordMessage |

	specificModel := self textProviderOrModel.
	contextClass := self selectedClassOrMetaClassIn: specificModel.
	source := self sourceBeforeCursorIn: specificModel.
	keywordMessage := IncompleteKeywordMessage
		in: source
		withRanges: (self parse: source in: contextClass and: specificModel).

	writtenKeywords := keywordMessage completeKeywords.
	prefix := keywordMessage selectorPrefix.
	self
		computeMessageEntriesOfReceiverWrittenAs: keywordMessage receiverSourceCode
		in: contextClass
		and: specificModel! !

!SmalltalkCompleter methodsFor: 'entries' stamp: 'HAW 23/Nov/2026, 10:02:16 pm (UTC)'!
notWrittenPartOf: anEntry

	^(self continuesWrittenKeywords: anEntry)
		ifTrue: [ (anEntry allButFirst: writtenKeywords size) asSymbol ]
		ifFalse: [ anEntry ]! !

!SmalltalkCompleter methodsFor: 'entries' stamp: 'HAW 23/Nov/2026, 9:58:41 pm (UTC)'!
startOfTextToReplace

	^super startOfTextToReplace + writtenKeywords size! !

!SmalltalkCompleter methodsFor: 'testing' stamp: 'HAW 23/Nov/2026, 10:02:16 pm (UTC)'!
continuesWrittenKeywords: anEntry

	^writtenKeywords notEmpty and: [ anEntry beginsWith: writtenKeywords ]! !

!SmalltalkCompleter methodsFor: 'message entries - private' stamp: 'HAW 23/Nov/2026, 10:04:44 pm (UTC)'!
computeMessageEntriesOfReceiverWrittenAs: aSourceCode in: contextClass and: specificModel

	canShowSelectorDocumentation := false.
	possibleInvalidSelectors := #().
	allRanges := self parse: aSourceCode in: contextClass and: specificModel.
	currentRange := allRanges lastIfEmpty: [ ^entries := #() ].
	possibleBinarySendRange := self lookForBinarySendRange.

	self computeMessageEntriesFor: aSourceCode in: contextClass and: specificModel! !

!SmalltalkCompleter methodsFor: 'keyboard' stamp: 'HAW 2/Dec/2026, 6:20:29 pm (UTC)'!
handleKeystrokeBefore: aKeyboardEvent

	doubleKeystrokeMonitor typed: aKeyboardEvent.

	^(self openCompletionMenuOfKeywordMessageFor: aKeyboardEvent)
		or: [ super handleKeystrokeBefore: aKeyboardEvent ]! !

!SmalltalkCompleter methodsFor: 'keyboard - private' stamp: 'HAW 2/Dec/2026, 6:21:09 pm (UTC)'!
asksForKeywordMessageCompletion: aKeyboardEvent

	^doubleKeystrokeMonitor isCompleted
		and: [ (aKeyboardEvent isCtrlSpace or: [ aKeyboardEvent isTab ])
		and: [ textMorph editor hasSelection not ]]! !

!SmalltalkCompleter methodsFor: 'keyboard - private' stamp: 'HAW 1/Dec/2026, 11:51:42 am (UTC)'!
openCompletionMenuFor: aKeyboardEvent

	keywordMessageBeingWritten := false.

	^super openCompletionMenuFor: aKeyboardEvent! !

!SmalltalkCompleter methodsFor: 'keyboard - private' stamp: 'HAW 2/Dec/2026, 6:14:04 pm (UTC)'!
openCompletionMenuOfKeywordMessage

	| wasMenuOpen |

	wasMenuOpen := menuMorph notNil.
	keywordMessageBeingWritten := true.
	self openCompletionMenu.
	keywordMessageBeingWritten := menuMorph notNil.
	(wasMenuOpen and: [ keywordMessageBeingWritten not ])
		ifTrue: [ self openCompletionMenu ].

	^keywordMessageBeingWritten! !

!SmalltalkCompleter methodsFor: 'keyboard - private' stamp: 'HAW 2/Dec/2026, 6:21:09 pm (UTC)'!
openCompletionMenuOfKeywordMessageFor: aKeyboardEvent

	^(self asksForKeywordMessageCompletion: aKeyboardEvent)
		and: [ self openCompletionMenuOfKeywordMessage ]! !

!SmalltalkCompleter methodsFor: 'entries - private' stamp: 'HAW 23/Nov/2026, 10:05:59 pm (UTC)'!
computeEntriesOfCodeBeforeCursor

	| source contextClass specificModel |

	specificModel := self textProviderOrModel.
	contextClass := self selectedClassOrMetaClassIn: specificModel.
	source := self sourceBeforeCursorIn: specificModel.

	writtenKeywords := ''.
	allRanges := self parse: source in: contextClass and: specificModel.
	currentRange := allRanges lastIfEmpty: [ ^entries := #() ].
	possibleInvalidSelectors := #().

	self
		computeEntriesOfCurrentRangeFor: source
		in: contextClass
		and: specificModel! !

!SmalltalkCompleter methodsFor: 'entries - private' stamp: 'HAW 23/Nov/2026, 10:04:44 pm (UTC)'!
computeEntriesOfCurrentRangeFor: aSourceCode in: contextClass and: specificModel

	currentRange end = aSourceCode size
		ifTrue: [
			self
				computeEntriesOfMessageOrIdentifiersFor: aSourceCode
				in: contextClass
				and: specificModel ]
		ifFalse: [
			self
				computeMessageEntriesWithEmptyPrefixFor: aSourceCode
				in: contextClass
				and: specificModel ]! !

!SmalltalkCompleter methodsFor: 'entries - private' stamp: 'HAW 23/Nov/2026, 9:58:41 pm (UTC)'!
sourceBeforeCursorIn: aTextProviderOrModel

	^(aTextProviderOrModel is: #CodeProvider)
		ifTrue: [ self allSource copyFrom: 1 to: position ]
		ifFalse: [ self workspaceFragmentBeforeCursor ]! !

!SmalltalkCompleter methodsFor: 'entries - private' stamp: 'HAW 23/Nov/2026, 10:04:44 pm (UTC)'!
workspaceFragmentBeforeCursor

	| allSource separator fragmentStart fragmentEnd |

	allSource := self allSource.
	separator := String newLineString, String newLineString.
	fragmentStart := 1.
	[ fragmentEnd := allSource
		indexOfSubCollection: separator
		startingAt: fragmentStart
		ifAbsent: [ position ].
	fragmentEnd < position ]
		whileTrue: [ fragmentStart := fragmentEnd + separator size ].

	^allSource copyFrom: fragmentStart to: position! !

!SmalltalkCompleter methodsFor: 'initialization' stamp: 'HAW 2/Dec/2026, 6:28:41 pm (UTC)'!
initialize

	super initialize.
	keywordMessageBeingWritten := false.
	writtenKeywords := ''.
	doubleKeystrokeMonitor := DoubleKeystrokeMonitor
		typedWithinMilliseconds: self class millisecondsForKeywordCompleterShortcut! !


!SmalltalkCompleter class methodsFor: 'keyboard' stamp: 'HAW 2/Dec/2026, 6:28:41 pm (UTC)'!
millisecondsForKeywordCompleterShortcut

	^300! !


!DoubleKeystrokeMonitor methodsFor: 'initialization' stamp: 'HAW 1/Dec/2026, 11:14:42 am (UTC)'!
initializeTypedWithinMilliseconds: aNumberOfMilliseconds

	maxMillisBetweenKeystrokes := aNumberOfMilliseconds.
	lastKeystroke := nil.
	completed := false! !

!DoubleKeystrokeMonitor methodsFor: 'typing' stamp: 'HAW 1/Dec/2026, 10:36:22 am (UTC)'!
typed: aKeyboardEvent

	completed :=  self is: aKeyboardEvent repetitionInTimeOf: lastKeystroke.
	lastKeystroke := completed
		ifTrue: [ nil ]
		ifFalse: [ aKeyboardEvent ]! !

!DoubleKeystrokeMonitor methodsFor: 'testing' stamp: 'HAW 1/Dec/2026, 10:34:15 am (UTC)'!
isCompleted

	^completed! !

!DoubleKeystrokeMonitor methodsFor: 'private' stamp: 'HAW 1/Dec/2026, 10:39:26 am (UTC)'!
is: aKeyboardEvent repetitionInTimeOf: aPreviousKeyboardEvent

	^aKeyboardEvent = aPreviousKeyboardEvent
		and: [ self was: aKeyboardEvent typedInTimeWindow: aPreviousKeyboardEvent ]! !

!DoubleKeystrokeMonitor methodsFor: 'private' stamp: 'HAW 1/Dec/2026, 11:14:42 am (UTC)'!
was: aKeyboardEvent typedInTimeWindow: aPreviousKeyboardEvent

	^ aKeyboardEvent timeStamp - aPreviousKeyboardEvent timeStamp
		<= maxMillisBetweenKeystrokes! !


!DoubleKeystrokeMonitor class methodsFor: 'instance creation' stamp: 'HAW 24/Nov/2026, 11:55:44 am (UTC)'!
typedWithinMilliseconds: aNumberOfMilliseconds

	^self new initializeTypedWithinMilliseconds: aNumberOfMilliseconds! !


!IncompleteKeywordMessage methodsFor: 'initialization' stamp: 'HAW 1/Dec/2026, 11:47:50 am (UTC)'!
initializeIn: aSourceCode withRanges: aCollectionOfRanges

	sourceCode := aSourceCode.
	ranges := aCollectionOfRanges.
	self initializeKeywordRanges! !

!IncompleteKeywordMessage methodsFor: 'initialization' stamp: 'HAW 1/Dec/2026, 11:49:59 am (UTC)'!
initializeKeywordRanges

	keywordRanges := self isWritingArgument 
		ifTrue: [ #() ]
		ifFalse: [ self topLevelRanges select: [ :aRange | aRange correspondsToKeyword ]]! !

!IncompleteKeywordMessage methodsFor: 'accessing' stamp: 'HAW 1/Dec/2026, 11:49:59 am (UTC)'!
completeKeywords

	^keywordRanges 
		inject: ''
		into: [ :keywords :aRange | keywords, (self sourceCodeOf: aRange) ]! !

!IncompleteKeywordMessage methodsFor: 'accessing' stamp: 'HAW 23/Nov/2026, 10:04:17 pm (UTC)'!
incompleteKeyword

	^self hasIncompleteKeyword
		ifTrue: [ self sourceCodeOf: ranges last ]
		ifFalse: [ '' ]! !

!IncompleteKeywordMessage methodsFor: 'accessing' stamp: 'HAW 1/Dec/2026, 11:49:59 am (UTC)'!
receiverSourceCode

	^keywordRanges 
		ifEmpty: [ '' ]
		ifNotEmpty: [ sourceCode first: keywordRanges first start - 1 ]! !

!IncompleteKeywordMessage methodsFor: 'accessing' stamp: 'HAW 23/Nov/2026, 10:04:17 pm (UTC)'!
selectorPrefix

	^self completeKeywords, self incompleteKeyword! !

!IncompleteKeywordMessage methodsFor: 'testing' stamp: 'HAW 23/Nov/2026, 9:58:17 pm (UTC)'!
endsWithToken

	^ranges notEmpty and: [ ranges last end = sourceCode size ]! !

!IncompleteKeywordMessage methodsFor: 'testing' stamp: 'HAW 23/Nov/2026, 10:04:17 pm (UTC)'!
hasIncompleteKeyword

	^self endsWithToken and: [ ranges last correspondsToUnaryOrKeyword ]! !

!IncompleteKeywordMessage methodsFor: 'testing' stamp: 'HAW 23/Nov/2026, 10:04:17 pm (UTC)'!
isWritingArgument

	^self endsWithToken and: [ self hasIncompleteKeyword not ]! !

!IncompleteKeywordMessage methodsFor: 'private' stamp: 'HAW 23/Nov/2026, 10:04:17 pm (UTC)'!
rangesBeforeIncompleteKeyword

	^self hasIncompleteKeyword
		ifTrue: [ ranges allButLast ]
		ifFalse: [ ranges ]! !

!IncompleteKeywordMessage methodsFor: 'private' stamp: 'HAW 23/Nov/2026, 9:58:17 pm (UTC)'!
sourceCodeOf: aRange

	^sourceCode copyFrom: aRange start to: aRange end! !

!IncompleteKeywordMessage methodsFor: 'private' stamp: 'HAW 23/Nov/2026, 10:04:17 pm (UTC)'!
topLevelRanges

	| topLevelRanges nestingLevel |

	topLevelRanges := OrderedCollection new.
	nestingLevel := 0.
	self rangesBeforeIncompleteKeyword reverseDo: [ :aRange |
		(aRange delimitsExpressionAt: nestingLevel) ifTrue: [ ^topLevelRanges ].
		nestingLevel := nestingLevel + aRange nestingChangeReadingBackwards.
		nestingLevel = 0 ifTrue: [ topLevelRanges addFirst: aRange ]].

	^topLevelRanges! !


!IncompleteKeywordMessage class methodsFor: 'instance creation' stamp: 'HAW 23/Nov/2026, 9:58:16 pm (UTC)'!
in: aSourceCode withRanges: aCollectionOfRanges

	^self new initializeIn: aSourceCode withRanges: aCollectionOfRanges! !


!SHRange methodsFor: 'accessing' stamp: 'HAW 23/Nov/2026, 9:58:16 pm (UTC)'!
nestingChangeReadingBackwards

	self correspondsToNestingEnd ifTrue: [ ^1 ].
	self correspondsToNestingStart ifTrue: [ ^-1 ].

	^0! !

!SHRange methodsFor: 'testing' stamp: 'HAW 23/Nov/2026, 9:58:16 pm (UTC)'!
correspondsToExpressionDelimiter

	^self isOfAnyTypeBeginningWith: #(
		statementSeparator cascadeSeparator chainSeparator ansiAssignment assignment return
		methodTempBar blockTempBar blockArgsBar pattern)! !

!SHRange methodsFor: 'testing' stamp: 'HAW 23/Nov/2026, 9:58:16 pm (UTC)'!
correspondsToKeyword

	^#(keyword incompleteKeyword undefinedKeyword) statePointsTo: type! !

!SHRange methodsFor: 'testing' stamp: 'HAW 23/Nov/2026, 9:58:16 pm (UTC)'!
correspondsToNestingEnd

	^self isOfAnyTypeBeginningWith: #(rightParenthesis blockEnd rightBrace arrayEnd)! !

!SHRange methodsFor: 'testing' stamp: 'HAW 23/Nov/2026, 9:58:16 pm (UTC)'!
correspondsToNestingStart

	^self isOfAnyTypeBeginningWith: #(leftParenthesis blockStart leftBrace arrayStart)! !

!SHRange methodsFor: 'testing' stamp: 'HAW 23/Nov/2026, 9:58:16 pm (UTC)'!
correspondsToUnaryOrKeyword

	^self correspondsToKeyword
		or: [ #(unary incompleteUnary undefinedUnary) statePointsTo: type ]! !

!SHRange methodsFor: 'testing' stamp: 'HAW 23/Nov/2026, 10:04:44 pm (UTC)'!
delimitsExpressionAt: aNestingLevel

	^aNestingLevel = 0
		and: [ self correspondsToNestingStart
		or: [ self correspondsToExpressionDelimiter ]]! !

!SHRange methodsFor: 'testing' stamp: 'HAW 23/Nov/2026, 10:04:44 pm (UTC)'!
isOfAnyTypeBeginningWith: aCollectionOfTypePrefixes

	^aCollectionOfTypePrefixes anySatisfy: [ :aTypePrefix |
		type beginsWith: aTypePrefix ]! !


!AutoCompleter methodsFor: 'entries' stamp: 'HAW 23/Nov/2026, 9:59:53 pm (UTC)'!
insertSelected
	
	| entry editor selEnd str |
	
	textMorph ifNil: [ ^false ].
	
	entry := self selectedEntryFormatted.
	(self canSelect: entry) ifFalse: [ ^true ].
	
	editor := textMorph editor.
	str := model actualContents string.
	selEnd := position.
	[selEnd < str size and: [ (str at: selEnd+1) tokenish ]] whileTrue: [ selEnd := selEnd + 1 ].
	(selEnd < str size and: [ (str at: selEnd+1) == $ ]) ifTrue: [ selEnd := selEnd + 1].
	editor selectFrom: self startOfTextToReplace to: selEnd.
	editor
		replaceSelectionWith: entry;
		deselectAndPlaceCursorAt: self startOfTextToReplace + (self newCursorPosition: entry).
	textMorph redrawNeeded.
	menuMorph delete.
	menuMorph := nil.
	
	^ true! !


!SmalltalkCompleter methodsFor: 'entries' stamp: 'HAW 1/Dec/2026, 11:58:29 am (UTC)'!
computeEntries

	keywordMessageBeingWritten
		ifTrue: [ self computeEntriesOfIncompleteKeywordMessage ]
		ifFalse: [ self computeEntriesOfCodeBeforeCursor ]! !

!SmalltalkCompleter methodsFor: 'entries' stamp: 'HAW 23/Nov/2026, 9:59:53 pm (UTC)'!
selectedEntryFormatted

	| selectedEntry |
	
	selectedEntry := self entries at: menuMorph selected.
	^currentRange correspondsToSymbol
		ifTrue: [ '#', selectedEntry ]
		ifFalse: [ (self notWrittenPartOf: selectedEntry) separateKeywords ]! !

!classDefinition: #SmalltalkCompleter category: #'Tools-Autocompletion'!
AutoCompleter subclass: #SmalltalkCompleter
	instanceVariableNames: 'parser selectorsClasses possibleInvalidSelectors canShowSelectorDocumentation possibleBinarySendRange allRanges currentRange keywordMessageBeingWritten writtenKeywords doubleKeystrokeMonitor'
	classVariableNames: 'AccessLock EntriesLimit Selectors'
	poolDictionaries: ''
	category: 'Tools-Autocompletion'!
