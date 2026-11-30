'From Cuis7.9 [latest update: #8407] on 30 November 2026 at 1:33:43 pm'!

!EntryFieldMorph methodsFor: 'event handling testing' stamp: 'jmv 30/Nov/2026, 4:32:13 pm (UTC)'!
isDisabled

	^self hasProperty: #disablesEditing! !


!InnerTextMorph methodsFor: 'event handling testing' stamp: 'jmv 30/Nov/2026, 4:32:17 pm (UTC)'!
isDisabled

	^self hasProperty: #disablesEditing! !


!EntryFieldMorph methodsFor: 'blink cursor' stamp: 'jmv 30/Nov/2026, 3:35:32 pm (UTC)'!
pauseBlinking
	"Show a solid cursor (non blinking) for a short while"
	pauseBlinking := true.
	self isDisabled ifFalse: [
		"Show cursor right now if needed"
		showTextCursor ifFalse: [
			showTextCursor := true.
			textCursorRect ifNotNil: [ :r | self invalidateLocalRect: r ]]]! !

!EntryFieldMorph methodsFor: 'events-processing' stamp: 'jmv 30/Nov/2026, 3:35:29 pm (UTC)'!
keyboardFocusChange: aBoolean
	aBoolean
		ifTrue: [
			"A hand is wanting to send us characters..."
			editor ifNil: [ self editor ].
			self isDisabled ifFalse: [
				self startBlinking ]]
		ifFalse: [
			self stopBlinking ].
	self redrawNeeded.! !


!InnerTextMorph methodsFor: 'event handling' stamp: 'jmv 30/Nov/2026, 3:35:36 pm (UTC)'!
keyboardFocusChange: aBoolean
	
	"The message is sent to a morph when its keyboard focus changes.
	The given argument indicates that the receiver is gaining (versus losing) the keyboard focus.
	In this case, all we need to do is to redraw border feedback"
	aBoolean
		ifTrue: [
			"A hand is wanting to send us characters..."
			editor ifNil: [ self editor storeSelectionInComposition ].	"Forces install"
			(self isDisabled not and: [ editor hasSelection not ]) ifTrue: [
				self startBlinking ]]
		ifFalse: [ self stopBlinking ].
	
	(owner notNil and: [ owner drawsKeyboardFocusIndicator ])
		ifTrue: [ owner redrawNeeded ]
		ifFalse: [
			"Selection might be shown differently when focused"
			self textComposition selectionRects do: [ :r | self invalidateLocalRect: r ]]	.! !

!InnerTextMorph methodsFor: 'private' stamp: 'jmv 30/Nov/2026, 3:35:42 pm (UTC)'!
selectionChanged
	self textComposition selectionRects do: [ :r | self invalidateLocalRect: r ].
	(self isDisabled not and: [ editor hasSelection not ])
		ifTrue: [ self hasKeyboardFocus ifTrue: [self startBlinking ]]
		ifFalse: [ self stopBlinking ]! !

!InnerTextMorph methodsFor: 'blinking cursor' stamp: 'jmv 30/Nov/2026, 3:35:39 pm (UTC)'!
pauseBlinking
	"Show a solid cursor (non blinking) for a short while"
	pauseBlinking := true.
	textComposition ifNotNil: [
		self isDisabled ifFalse: [
			"Show cursor right now if needed"
			textComposition showTextCursor ifFalse: [
				textComposition showTextCursor: true ]]]! !


!SimpleEditor methodsFor: 'accessing' stamp: 'jmv 30/Nov/2026, 3:35:45 pm (UTC)'!
replaceSelectionWith: aString
	"Deselect, and replace the selection text by aText."

	| start stop |
	morph isDisabled ifTrue: [
		^ self ].

	morph aboutToEdit.
	start := self startIndex.
	stop := self stopIndex.
	(start = stop and: [aString size = 0]) ifFalse: [
		string := string copyReplaceFrom: start to: stop-1 with: aString.	
		self deselectAndPlaceCursorAt:  start + aString size.
		self userHasEdited  " -- note text now dirty" ]! !


!TextEditor methodsFor: 'accessing' stamp: 'jmv 30/Nov/2026, 3:35:54 pm (UTC)'!
replaceSelectionWith: aTextOrString
	"Deselect, and replace the selection text by aText."
	"This is a user command, and generates undo"

	| start stop replacement |

	morph isDisabled ifTrue: [
		^ self ].

	morph aboutToEdit.
	start := self startIndex.
	stop := self stopIndex.
	(aTextOrString isEmpty and: [stop > start]) ifTrue: [
		"If deleting, then set emphasisHere from 1st character of the deletion"
		emphasisHere := (model actualContents attributesAt: start) select: [:att |
			att mayBeExtended]].

	(start = stop and: [ aTextOrString isEmpty ]) ifFalse: [
		replacement := self addAttributesForPasting: aTextOrString.
		model logUndoAndReplaceFrom: start to: stop - 1 with: replacement.
		textComposition
			recomposeFrom: start
			to:  start + replacement size - 1
			delta: replacement size - (stop-start).
		self deselectAndPlaceCursorAt: start + replacement size.
		self userHasEdited.  " -- note text now dirty"
		morph updateFromTextComposition ].

	morph possiblyChanged! !

!TextEditor methodsFor: 'private' stamp: 'jmv 30/Nov/2026, 3:35:48 pm (UTC)'!
applyAttribute: aTextAttribute
	"The user selected aTextAttribute via shortcut, menu or other means.
	If there is a selection, apply the attribute to the selection.
	In any case use the attribute for the user input (emphasisHere)"
	"This generates undo"
	| anythingDone interval |

	morph isDisabled ifTrue: [
		^ self ].

	anythingDone := false.
	emphasisHere := Text addAttribute: aTextAttribute toArray: emphasisHere.

	interval := self selectionInterval.
	(interval notEmpty or: [ aTextAttribute isParagraphAttribute ])
		ifTrue: [
			anythingDone := true.
			model logUndoAndAddAttribute: aTextAttribute from: interval first to: interval last.
			textComposition recomposeFrom: interval first to: interval last delta: 0 ].

	anythingDone ifTrue: [
		self recomputeSelection.	"Needed so visible selection is updated to reflect new visual extent of selection"
		self userHasEdited ].

	"Even if nothing done, emphasisHere might have changed"
	morph possiblyChanged.! !

!TextEditor methodsFor: 'undo & redo' stamp: 'jmv 30/Nov/2026, 3:35:51 pm (UTC)'!
redo

	morph isDisabled ifTrue: [
		^ self ].

	model redoAndEvaluate: [ :modelUpdated :newCursorPos |
		newCursorPos
			ifNil: [ self recomputeSelection ]
			ifNotNil: [ self markIndex: newCursorPos pointIndex: newCursorPos ].
		modelUpdated ifTrue: [
			self userHasEdited.
			textComposition composeAll.			"this could be made more specific..."
			morph possiblyChanged ]]! !

!TextEditor methodsFor: 'undo & redo' stamp: 'jmv 30/Nov/2026, 3:35:57 pm (UTC)'!
undo

	morph isDisabled ifTrue: [
		^ self ].

	model undoAndEvaluate: [ :modelUpdated :newCursorPos |
		newCursorPos
			ifNil: [ self recomputeSelection ]
			ifNotNil: [ self markIndex: newCursorPos pointIndex: newCursorPos ].
		modelUpdated ifTrue: [
			self userHasEdited.
			textComposition composeAll.				"this could be made more specific..."
			morph possiblyChanged ]]! !

