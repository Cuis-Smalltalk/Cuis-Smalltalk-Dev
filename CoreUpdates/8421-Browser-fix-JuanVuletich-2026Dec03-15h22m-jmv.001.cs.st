'From Cuis7.9 [latest update: #8419] on 3 December 2026 at 3:33:45 pm'!

!Browser methodsFor: 'message category list' stamp: 'jmv 3/Dec/2026, 6:25:14 pm (UTC)'!
messageCategory: aSymbol
	"Set the selected message category to the argument."
	
	(self messageCategoryList includes: aSymbol) ifTrue: [
		selectedMessageCategory := aSymbol.
		selectedMessage := nil.
		self changed: #messageCategorySelectionChanged.
		self changed: #messageCategoryListIndex. "update my selection"
		self changed: #messageList.
		self editSelection: #newMessage.
		self changed: #relabel.
		self acceptedContentsChanged ].! !


!Browser methodsFor: 'class list' stamp: 'jmv 3/Dec/2026, 2:39:53 pm (UTC)'!
classListIndex: anInteger
	"Set anInteger to be the index of the current class selection."

	| className recent canSelectClass classList prevSelectedClassName prevSelectedMethodCat prevSelectedMessage |
	classList := self classList.
	canSelectClass := classList isInBounds: anInteger.
	prevSelectedClassName := selectedClassName.
	selectedClassName := canSelectClass ifTrue: [
		classList at: anInteger
			ifPresent: [:newClass | newClass name asSymbol]
			ifAbsent: nil ].
	self setClassOrganizer.
	prevSelectedMethodCat := selectedMessageCategory.
	selectedMessageCategory := nil.
	prevSelectedMessage := selectedMessage.
	selectedMessage := nil.

	self classCommentIndicated ifFalse: [
		self editSelection: (canSelectClass
			ifTrue: [#editClass]
			ifFalse: [ metaClassIndicated | selectedSystemCategory isNil
				ifTrue: [#none]
				ifFalse: [#newClass]])].

	self selectedClass ifNotNil: [
		recent := self class recentClasses.
		className := self selectedClass name.
		(recent includes: className) ifTrue: [recent remove: className].
		recent addFirst: className.
		recent size > 16 ifTrue: [recent removeLast]].

	self changed: #classCommentText.
	self changed: #classListIndex.	"update my selection"
	self changed: #messageCategoryList.
	self changed: #messageList.
	self changed: #relabel.
	self acceptedContentsChanged.
	prevSelectedClassName = selectedClassName
		ifTrue: [
			"If clicked on already selected class, don't select selector, so class definition is shown" ]
		ifFalse: [
			self messageCategory: prevSelectedMethodCat.
			self setSelector: prevSelectedMessage "Overriding category if needed"].! !

!Browser methodsFor: 'message category list' stamp: 'jmv 3/Dec/2026, 6:31:36 pm (UTC)'!
messageCategoryListIndex: index
	"Set the selected message category to be the one indexed by anInteger."

	| prevSelectedMessage |
	selectedMessageCategory := index = 0 ifFalse: [self messageCategoryList at: index ].
	prevSelectedMessage := selectedMessage.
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
	self acceptedContentsChanged.
	(self messageList includes: prevSelectedMessage)
		ifTrue: [
			self setSelector: prevSelectedMessage ].! !

