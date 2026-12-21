'From Cuis7.11 [latest update: #8442] on 18 December 2026 at 9:52:28 am'!

!CodeHistory methodsFor: 'add / update' stamp: 'jmv 18/Dec/2026, 12:51:14 pm (UTC)'!
addLibraryIndex: libraryIndex positionIndex: positionIndex prevItem: prevItem nextItem: nextItem

	count * 5 = itemsData size ifTrue: [
		itemsData := itemsData grownTo: count + (count // 10 max: 1000) * 5 ].

	itemsData at: count*5+1 put: libraryIndex.
	itemsData at: count*5+2 put: positionIndex.
	itemsData at: count*5+4 put: prevItem.
	itemsData at: count*5+5 put: nextItem.
	count := count + 1.
	^count! !

!CodeHistory methodsFor: 'add / update' stamp: 'jmv 18/Dec/2026, 12:50:55 pm (UTC)'!
at: index updateNextItem: aNumber
	itemsData at: index-1*5+5 put: aNumber.! !

!CodeHistory methodsFor: 'add / update' stamp: 'jmv 18/Dec/2026, 12:50:58 pm (UTC)'!
at: index updatePrevItem: aNumber
	itemsData at: index-1*5+4 put: aNumber.! !

!CodeHistory methodsFor: 'querying' stamp: 'jmv 18/Dec/2026, 12:51:01 pm (UTC)'!
libraryIndexAt: index
	^itemsData at: index-1*5+1! !

!CodeHistory methodsFor: 'querying' stamp: 'jmv 18/Dec/2026, 12:51:05 pm (UTC)'!
nextItemIndexAt: index
	^itemsData at: index-1*5+5! !

!CodeHistory methodsFor: 'querying' stamp: 'jmv 18/Dec/2026, 12:51:07 pm (UTC)'!
positionIndexAt: index
	^itemsData at: index-1*5+2! !

!CodeHistory methodsFor: 'querying' stamp: 'jmv 18/Dec/2026, 12:51:11 pm (UTC)'!
prevItemIndexAt: index
	^itemsData at: index-1*5+4! !

"Postscript:
Leave the line above, and replace the rest of this comment by a useful one.
Executable statements should follow this comment, and should
be separated by periods, with no exclamation points (!!).
Be sure to put any further comments in double-quotes, like this one."
(CodeHistory >> #addLibraryIndex:positionIndex:prevItem:nextItem:) historyPointer: 0.
(CodeHistory >> #at:updateNextItem:) historyPointer: 0.
(CodeHistory >> #at:updatePrevItem:) historyPointer: 0.
(CodeHistory >> #libraryIndexAt:) historyPointer: 0.
(CodeHistory >> #nextItemIndexAt:) historyPointer: 0.
(CodeHistory >> #positionIndexAt:) historyPointer: 0.
(CodeHistory >> #prevItemIndexAt:) historyPointer: 0.
CodeHistory initialize.!

