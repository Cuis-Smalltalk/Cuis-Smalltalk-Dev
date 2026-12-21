'From Cuis7.11 [latest update: #8451] on 21 December 2026 at 6:01:25 pm'!

!ClassDescription methodsFor: 'instance variables' stamp: 'tk 13/Dec/1997, 5:21:00 pm (UTC)'!
commentStamp: changeStamp prior: indexAndOffset
	"Prior source link ignored when filing in.
	This method is included only for compatibility, and will be removed in the future."

	^ ClassCommentReader new setClass: self
				category: #Comment
				changeStamp: changeStamp! !

