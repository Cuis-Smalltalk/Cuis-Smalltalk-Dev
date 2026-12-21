'From Cuis7.11 [latest update: #8444] on 16 December 2026 at 12:46:37 pm'!

!CodeHistory commentStamp: 'jmv 15/Dec/2026, 11:30:28 am (UTC)'!
Usually there's only one instance of me.

itemsData, count:
	A collection of entries holding a point in history of a CompiledMethod or ClassDefinition.
	libraryIndex:
		States who defined / removed the method or class, and where the method / class definition resides.
			16r00000000 : 	No Source
			16rFFFFFFFF : 	Sources file
			16rFFFFFFFE : 	Changes file
			Any other : 		Library number in Library Registry
	positionIndex: 
		Position of source code.
			16r00000000 :	No Source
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


!CodeHistory methodsFor: 'add / update' stamp: 'jmv 15/Dec/2026, 12:20:40 pm (UTC)'!
addMethodRemoval: oldMethod
	"oldMethod is about to be removed. Add an entry to the CodeHistory."

	| newItem prevItem libIndex posIndex |
	
	"Add en entry in CodeHistory for the removal"
	libIndex := 16rFFFFFFFE . "Changes, because interactive by user. See senders."
	posIndex := 16rFFFFFFFF.
	prevItem := oldMethod historyPointer.
	newItem := self addLibraryIndex: libIndex positionIndex: posIndex prevItem: prevItem nextItem: 0.

	"If oldMethod was already in CodeHistory, update its previous entry"
	(prevItem > 0 and: [
	prevItem < 16rFC000000]) ifTrue: [
		self at: prevItem updateNextItem: newItem ].

	"Store the new item in removals.
	This will let us keep the chain of items in case the method is added again."
	removals at: oldMethod asMethodReference put: newItem.! !

!CodeHistory methodsFor: 'add / update' stamp: 'jmv 15/Dec/2026, 12:01:31 pm (UTC)'!
addMethodVersion: newMethod libraryIndex: libIndex positionIndex: posIndex oldVersionOrNil: oldMethod
	"A new method (possibly a new version of oldMethod) was saved to .changes file and is about to be installed.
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
	newItem := self addLibraryIndex: libIndex positionIndex: posIndex prevItem: prevItem nextItem: 0.

	"If method already in CodeHistory, update its previous entry to point to new entry as nextItem"
	(prevItem > 0 and: [
	prevItem < 16rFC000000]) ifTrue: [
		self at: prevItem updateNextItem: newItem ].

	"Make method point to the entry just added"
	newMethod historyPointer: newItem.! !

!CodeHistory methodsFor: 'services' stamp: 'jmv 15/Dec/2026, 12:27:22 pm (UTC)'!
indexAndPositionFrom: methodHistoryPointer intoSourcesFiles: methodDefInSourcesFilesBlock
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

