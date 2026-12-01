'From Cuis7.9 [latest update: #8411] on 1 December 2026 at 12:14:23 pm'!

!UnicodeString methodsFor: 'testing' stamp: 'jmv 1/Dec/2026, 3:07:06 pm (UTC)'!
isValidUnicode
	"Rather expensive."

	^Character isValidUtf8: bytes! !


!FileList methodsFor: 'private' stamp: 'jmv 1/Dec/2026, 3:14:13 pm (UTC)'!
readContentsBrief: brevityFlag
	"Read the contents of the receiver's selected file, unless it is too long, in which case show just the first part characters. Don't create a file if it doesn't already exist."
	
	| fileSize firstPart firstPartSize |
	firstPartSize := 1e6.
	directory // fileName readStreamDo: [ :f |
		
		f ifNil: [^ 'For some reason, this file cannot be read'].
		
		(brevityFlag not or: [(fileSize := f size) <= (1.2*firstPartSize) ]) ifTrue: [
			acceptedContentsCache := f contentsOfEntireFile.
			acceptedContentsCache isValidUnicode
				ifFalse: [ ^self readContentsHex: false ].
			brevityState := #fullFile.   "don't change till actually read"
			^ acceptedContentsCache ].
		
		"if brevityFlag is true, don't display long files when first selected"
		firstPart := f next: firstPartSize.
		firstPart isValidUnicode
			ifFalse: [ ^self readContentsHex: brevityFlag ].
	].

	acceptedContentsCache :=
'File ''{1}'' is {2} characters long.
You may use the ''get'' command to read the entire file.

Here are the first {3} characters...
------------------------------------------
{4}
------------------------------------------
... end of the first {3} characters.' format: {fileName. fileSize. firstPartSize. firstPart}.
	brevityState := #briefFile.   "don't change till actually read"
	^ acceptedContentsCache! !

