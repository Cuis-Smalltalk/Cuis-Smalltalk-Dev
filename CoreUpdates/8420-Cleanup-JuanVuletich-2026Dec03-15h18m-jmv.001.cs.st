'From Cuis7.9 [latest update: #8419] on 3 December 2026 at 3:22:08 pm'!

!Browser methodsFor: 'message category list' stamp: 'jmv 3/Dec/2026, 6:19:39 pm (UTC)'!
messageCategoryListIndex: index
	"Set the selected message category to be the one indexed by anInteger."
	
	selectedMessageCategory := index = 0 ifFalse: [self messageCategoryList at: index ].
	selectedMessage := nil.
	self changed: #messageCategorySelectionChanged.
	self changed: #messageCategoryListIndex. "update my selection"
	self changed: #messageList.
	self editSelection: (index > 0
		ifTrue: [#newMessage]
		ifFalse: [self classListIndex > 0
			ifTrue: [#editClass]
			ifFalse: [#newClass]]).
	self changed: #relabel.
	self acceptedContentsChanged.! !

!Browser methodsFor: 'message list' stamp: 'jmv 3/Dec/2026, 6:19:53 pm (UTC)'!
messageListIndex: index
	"Set the selected message selector to be the one indexed by anInteger."

	selectedMessage := index = 0 ifFalse: [ self messageList at: index ].
	self editSelection: (index > 0
		ifTrue: [#editMessage]
		ifFalse: [self messageCategoryListIndex > 0
			ifTrue: [#newMessage]
			ifFalse: [self classListIndex > 0
				ifTrue: [#editClass]
				ifFalse: [#newClass]]]).
	self changed: #messageListIndex. "update my selection"
	self changed: #relabel.
	self acceptedContentsChanged! !

!methodRemoval: SequenceableCollection #ifInBounds:ifNot: stamp: 'jmv 3/Dec/2026, 6:20:15 pm (UTC)'!
SequenceableCollection removeSelector: #ifInBounds:ifNot:!
