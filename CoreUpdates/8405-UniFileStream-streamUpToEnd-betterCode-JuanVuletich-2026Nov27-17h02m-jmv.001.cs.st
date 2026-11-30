'From Cuis7.9 [latest update: #8404] on 27 November 2026 at 5:08:04 pm'!

!UnicodeString methodsFor: 'private' stamp: 'jmv 27/Nov/2026, 8:02:52 pm (UTC)'!
privateBytes: utf8ByteArray codePointCount: aNumberOrNil
	"Initialize the receiver.
	If aNumberOrNil is known, take it.
	(for instance, if utf8ByteArray only holds ASCII characters, then aNumberOrNil should equal utf8ByteArray size)
	This is an important optimization."

	bytes := utf8ByteArray.
	count := aNumberOrNil.
	strideIndex := nil.
	hash := nil.! !


!UnicodeString class methodsFor: 'instance creation' stamp: 'jmv 27/Nov/2026, 8:04:59 pm (UTC)'!
fromUtf8Bytes: utf8ByteArray codePointCount: aNumber
	"Prefer this method over #fromUtf8Bytes: if the number of CodePoints encoded in utf8ByteArray is known.
	This is an important optimization, especially if ASCII (i.e. utfByteArray size = aNumber).
	Note: The received ByteArray argument should not be modified elsewhere. Pass a copy if needed."

	^self basicNew privateBytes: utf8ByteArray codePointCount: aNumber! !


!UnicodeReadAdaptor methodsFor: 'reading' stamp: 'jmv 27/Nov/2026, 8:07:08 pm (UTC)'!
streamUpToEnd
	"Answer the contents of our stream, from current postion to end, seen from our perspective:
	Stream bytes as CodePoints (prefer UTF-8, but answer ISO-8859-1 if invalid UTF-8).
	Leave stream at the end position."

	^UnicodeString fromUtf8Bytes: stream bytesUpToEnd! !

