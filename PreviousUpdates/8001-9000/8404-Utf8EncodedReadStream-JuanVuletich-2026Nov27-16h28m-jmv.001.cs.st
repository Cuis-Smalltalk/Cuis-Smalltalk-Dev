'From Cuis7.9 [latest update: #8402] on 27 November 2026 at 4:28:51 pm'!
!classDefinition: #Utf8EncodedReadStream category: #'Collections-Streams'!
ReadStream subclass: #Utf8EncodedReadStream
	instanceVariableNames: ''
	classVariableNames: ''
	poolDictionaries: ''
	category: 'Collections-Streams'!

!Utf8EncodedReadStream commentStamp: '<historical>'!
A ReadStream on a ByteArray that reads Character (Unicode code points) and UnicodeString.
Similar to UniFileStream and compatible with it, but reading from a ByteArray instear of a File.

#position and #position: are in bytes, not in code points!! Same for #size.
(Donde más está documentado esto????)!


!Utf8EncodedReadStream methodsFor: 'accessing' stamp: 'jmv 26/Nov/2026, 8:40:46 pm (UTC)'!
collectionSpecies
	^UnicodeString! !

!Utf8EncodedReadStream methodsFor: 'reading' stamp: 'jmv 26/Nov/2026, 8:57:14 pm (UTC)'!
contents
	^UnicodeString fromUtf8Bytes: super contents! !

!Utf8EncodedReadStream methodsFor: 'reading' stamp: 'jmv 26/Nov/2026, 9:00:20 pm (UTC)'!
next
	"Answer the next object in the Stream represented by the receiver."
	^self nextCodePoint! !

!Utf8EncodedReadStream methodsFor: 'reading' stamp: 'jmv 26/Nov/2026, 9:01:14 pm (UTC)'!
next: n
	"Read n Characters (i.e. n Unicode CodePoints), or until the end of the data.
	Answer them, from current postion to end, seen from our perspective:
	Stream bytes as CodePoints (prefer UTF-8, but answer ISO-8859-1 if invalid UTF-8).
	Answer is an instance of UnicodeString."

	| utf8 codePointCount |
	codePointCount := 0.
	utf8 := ByteArray streamContents: [ :utf8Stream |
		[ codePointCount = n or: [self atEnd] ] whileFalse: [
			self
				nextUtf8BytesAndCodePointInto: [ :byte1 :byte2 :byte3 :byte4 |
					utf8Stream nextPut: byte1.
					byte2 ifNotNil: [
						utf8Stream nextPut: byte2.
						byte3 ifNotNil: [
							utf8Stream nextPut: byte3.
							byte4 ifNotNil: [
								utf8Stream nextPut: byte4 ]]].
					codePointCount := codePointCount + 1]
				into: nil ]].
	^UnicodeString fromUtf8Bytes: utf8 codePointCount: codePointCount.! !

!Utf8EncodedReadStream methodsFor: 'reading' stamp: 'jmv 26/Nov/2026, 9:02:26 pm (UTC)'!
next: n into: aCollection startingAt: startIndex
	"Read n objects into the given collection. 
	Return aCollection or a partial copy if less than
	n elements have been read."
	| obj |
	0 to: n-1 do: [ :i |
		(obj := self next) ifNil: [ ^aCollection copyFrom: 1 to: startIndex+i-1 ].
		aCollection at: startIndex+i put: obj].
	^aCollection! !

!Utf8EncodedReadStream methodsFor: 'reading' stamp: 'jmv 26/Nov/2026, 9:03:01 pm (UTC)'!
peek
	"Answer what would be returned if the message next were sent to the receiver.
	If the receiver is at the end, answer nil.  "

	| next currentPosition |
	self atEnd ifTrue: [^ nil].
	currentPosition := self position.
	next := self next.
	self position: currentPosition.
	^ next! !

!Utf8EncodedReadStream methodsFor: 'reading' stamp: 'jmv 26/Nov/2026, 9:03:27 pm (UTC)'!
readInto: byteArray startingAt: startIndex count: count
	"Read n objects into the given collection. 
	Return aCollection or a partial copy if less than
	n elements have been read."

	self shouldNotImplement! !

!Utf8EncodedReadStream methodsFor: 'reading' stamp: 'jmv 26/Nov/2026, 8:49:59 pm (UTC)'!
skip
	"Skips one object in the receiver's future sequence values."

	self next! !

!Utf8EncodedReadStream methodsFor: 'reading' stamp: 'jmv 26/Nov/2026, 8:49:48 pm (UTC)'!
skip: n
	n < 0 ifTrue: [
		^n negated timesRepeat: [ self skipBack ]].
	n timesRepeat: [ self skip ].! !

!Utf8EncodedReadStream methodsFor: 'reading' stamp: 'jmv 26/Nov/2026, 9:06:40 pm (UTC)'!
skipBack
	| savePos try |
	savePos := self position.

	"Try going back one byte. If ASCII, then OK, we are done.
	If not, don't assume ISO-8859-1 so lightly!!"
	try := savePos-1.
	self position: try.
	self nextByte < 128 ifTrue: [
		^self position: try ].

	"Try going back two bytes. If doing #next leaves us at savePosition, we found a two byte CodePoint."
	try := try-1.
	self position: try.
	(self next notNil and: [ self position = savePos ]) ifTrue: [
		^self position: try ].

	"Try going back three bytes. If doing #next leaves us at savePosition, we found a three byte CodePoint."
	try := try-1.
	self position: try.
	(self next notNil and: [ self position = savePos ]) ifTrue: [
		^self position: try ].

	"Try going back four bytes. If doing #next leaves us at savePosition, we found a four byte CodePoint."
	try := try-1.
	self position: try.
	(self next notNil and: [ self position = savePos ]) ifTrue: [
		^self position: try ].

	"Havent found a valid UTF-8 sequence that ends just before savePos.
	It means back byte is an ISO-8859-1 Character"
	self position: savePos-1.! !

!Utf8EncodedReadStream methodsFor: 'reading' stamp: 'jmv 26/Nov/2026, 9:07:56 pm (UTC)'!
upTo: delimiter delimiterIsTerminator: delimiterIsTerminator
	"Answer a subcollection from the current access position to the 
	occurrence of delimiter in the receiver. 

	If delimiterIsTerminator is false, delimiter is considered a separator:
		- Skip delimiter, but don't include it in the answer.
		- If delimiter is not found, answer the entire rest of the receiver.

	If delimiterIsTerminator is true, answer will end with delimeter:
		- Read delimiter, include it in the answer.
		- If delimiter is not found, answer nil and don't advance receiver at all.
	This is especially useful if we are appended new stuff while simultaneusly being read."

	| prevPosition answer |
	prevPosition := self position.
	answer := self collectionSpecies streamContents: [ :newStream | | element |
		[self atEnd or: [(element := self next) = delimiter]]
			whileFalse: [newStream nextPut: element].
		delimiterIsTerminator ifTrue: [
			element = delimiter
				ifTrue: [newStream nextPut: element]
				ifFalse: [
					self position: prevPosition.
					^ nil ]]].
	^answer.! !

!Utf8EncodedReadStream methodsFor: 'reading' stamp: 'jmv 26/Nov/2026, 9:11:20 pm (UTC)'!
upToEnd
	^UnicodeString fromUtf8Bytes: (collection copyFrom: position to: readLimit)! !

!Utf8EncodedReadStream methodsFor: 'testing' stamp: 'jmv 26/Nov/2026, 8:46:26 pm (UTC)'!
isBinary
	"Return true if the receiver is a binary byte stream"
	^false! !

!Utf8EncodedReadStream methodsFor: 'testing' stamp: 'jmv 26/Nov/2026, 8:46:44 pm (UTC)'!
isText
	"Return true if the receiver is a Text stream"
	^false! !

!Utf8EncodedReadStream methodsFor: 'private' stamp: 'jmv 26/Nov/2026, 8:58:37 pm (UTC)'!
nextByte
	"Answer the next object in the Stream represented by the receiver."

	^position >= readLimit
		ifFalse: [collection at: (position := position + 1)]! !

!Utf8EncodedReadStream methodsFor: 'private' stamp: 'jmv 26/Nov/2026, 9:00:07 pm (UTC)'!
nextCodePoint
	| answer |
	answer := nil.
	self nextUtf8BytesAndCodePointInto: nil into: [ :codePoint |
		answer := Character codePoint: codePoint ].

	"If we'd skipped BOM, try again. See comment at
	utf8BytesAndCodePointFor:byte2:byte3:byte4:into:into:
	Feel free to blame Microsoft for this nonsense."
	answer ifNil: [
		(self position = 3 and: [self atEnd not]) ifTrue: [
			answer := self nextCodePoint ]].

	^answer! !

!Utf8EncodedReadStream methodsFor: 'private' stamp: 'jmv 26/Nov/2026, 8:59:19 pm (UTC)'!
nextUtf8BytesAndCodePointInto: bytesBlock into: codePointBlock
	"Find the next UTF-8 CodePoint from this file, assuming next byte is ISO 8859-1 if invalid UTF-8,
	or nil if at the end of the file."

	| bytesConsumed previousPosition |
	previousPosition := self position.
	bytesConsumed := 0.
	self nextByte ifNotNil: [ :byte1 |
		bytesConsumed := Character
			utf8BytesAndCodePointFor: byte1
			byte2: self nextByte
			byte3: self nextByte
			byte4: self nextByte
			into: bytesBlock
			into: codePointBlock
			assumeLatinIfInvalid: true ].
	self position: previousPosition + bytesConsumed.! !

!Utf8EncodedReadStream methodsFor: 'private' stamp: 'jmv 26/Nov/2026, 8:53:15 pm (UTC)'!
nextWordsInto: aBitmap
	self shouldNotImplement! !

!Utf8EncodedReadStream methodsFor: 'private' stamp: 'jmv 26/Nov/2026, 8:53:12 pm (UTC)'!
useBytes
	self shouldNotImplement! !

