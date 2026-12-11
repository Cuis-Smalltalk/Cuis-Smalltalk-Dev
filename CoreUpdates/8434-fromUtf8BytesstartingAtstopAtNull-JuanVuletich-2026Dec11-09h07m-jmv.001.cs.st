'From Cuis7.9 [latest update: #8432] on 11 December 2026 at 9:23:42 am'!

!String class methodsFor: 'instance creation' stamp: 'jmv 11/Dec/2026, 12:17:04 pm (UTC)'!
fromUtf8Bytes: aByteArray startingAt: start stopAtNull: stopAtNullChar
	"Convert the given string from UTF-8 to the Byte String internal encoding: ISO Latin-1 (ISO 8859-1).
	Discard any code points that can not be represented.
	If stopAtNullChar, stop at the first null, and don't include it."

	^ self streamContents: [ :strm | | s byteIndex n doStop |
		s := aByteArray size.
		byteIndex := start.
		doStop := false.
		[  byteIndex <= s and: [doStop not]] whileTrue: [
			n := Character utf8BytesAndCodePointAt: byteIndex in: aByteArray
				into: nil
				into: [ :codePoint |
					codePoint = 0 ifTrue: [
						doStop := stopAtNullChar ].
					doStop ifFalse: [
						codePoint < 256 ifTrue: [
							strm nextPut: (Character codePoint: codePoint) ]]].
			byteIndex := byteIndex + n ]]! !


!UnicodeString class methodsFor: 'instance creation' stamp: 'jmv 11/Dec/2026, 12:22:44 pm (UTC)'!
fromUtf8Bytes: aByteArray startingAt: start stopAtNull: stopAtNullChar
	"Convert the given string from UTF-8 to the Byte String internal encoding: ISO Latin-1 (ISO 8859-1).
	Discard any code points that can not be represented.
	If stopAtNullChar, stop at the first null, and don't include it."

	| stop |
	stop := stopAtNullChar
		ifTrue: [(ByteArray indexOfByte: 0 inBytes: aByteArray startingAt: start)-1]
		ifFalse: [aByteArray size].
	^self basicNew privateBytes: (aByteArray copyFrom: start to: stop) codePointCount: nil.! !


!String class methodsFor: 'instance creation' stamp: 'jmv 11/Dec/2026, 12:15:17 pm (UTC)'!
fromUtf8Bytes: aByteArray
	"Convert the given bytes from UTF-8 to the internal encoding: ISO Latin-1 (ISO 8859-1).
	Discard any code points that can not be represented.
	Use with caution. If in doubt, send this message to CharacterSequence instead."

	"Fast lane."
	(String isAscii: aByteArray) ifTrue: [
		^aByteArray asString ].

	"Need to do UTF-8 decoding."
	^self fromUtf8Bytes: aByteArray startingAt: 1 stopAtNull: false! !

!methodRemoval: String class #fromUtf8Bytes:trimLastNull: stamp: 'jmv 11/Dec/2026, 12:15:29 pm (UTC)'!
String class removeSelector: #fromUtf8Bytes:trimLastNull:!
