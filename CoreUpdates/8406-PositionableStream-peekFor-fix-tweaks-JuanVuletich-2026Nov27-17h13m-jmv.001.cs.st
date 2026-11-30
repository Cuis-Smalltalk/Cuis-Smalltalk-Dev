'From Cuis7.9 [latest update: #8405] on 27 November 2026 at 5:18:58 pm'!

!Utf8EncodedReadStream commentStamp: '<historical>'!
A ReadStream on a ByteArray that reads Character (Unicode code points) and UnicodeString.
Similar to UniFileStream and compatible with it, but reading from a ByteArray instead of a File.

#position and #position: are in bytes, not in code points!! Same for #size.!


!UniFileStream commentStamp: '<historical>'!
A new FileStream for Cuis.

Writes bytes. Binary content is stored verbatim. String is stored in UTF-8, but invalid UTF-8 sequences are interpreted as Latin-1 Characters (i.e. ISO-8859-1).

#position and #position: are in bytes, not in code points!! Same for #size.!


!Utf8EncodedWriteStream commentStamp: 'jmv 27/Nov/2026, 8:17:32 pm (UTC)'!
A WriteStream on a ByteArray that accepts Character (Unicode code points) and UnicodeString, encoding them in UTF-8.
It also accepts bytes (SmallIntegers in [0 .. 255]).

#position and #position: are in bytes, not in code points!! Same for #size, #skip:, #skip and #skipBack.!


!PositionableStream methodsFor: 'reading' stamp: 'jmv 26/Nov/2026, 8:44:49 pm (UTC)'!
peekFor: anObject 
	"Answer false and do not move the position if self next ~= anObject or if the
	receiver is at the end. Answer true and increment position if self next = anObject."

	| currentPosition nextObject |
	self atEnd ifTrue: [^false].
	currentPosition := self position.
	nextObject := self next.
	"peek for matching element"
	anObject = nextObject ifTrue: [^true].
	"gobble it if found"
	self position: currentPosition.
	^false! !

