'From Cuis7.9 [latest update: #8414] on 2 December 2026 at 4:31:16 pm'!

!Time methodsFor: 'printing' stamp: 'jmv 2/Dec/2026, 5:39:50 pm (UTC)'!
print24: hr24 showSeconds: showSeconds showSecondsFraction: showSecondsFraction on: aStream
	"Format is 'hh:mm:ss' or 'h:mm:ss am'  or, if showSeconds is false, 'hh:mm' or 'h:mm am'"

	| h m s |
	h := self hour.
	m := self minute.
	s := self second.
	hr24
		ifTrue: [
			h < 10 ifTrue: [ aStream nextPutAll: '0' ].
			h printOn: aStream ]
		ifFalse: [
			h > 12
				ifTrue: [h - 12 printOn: aStream]
				ifFalse: 
					[h < 1
						ifTrue: [ 12 printOn: aStream ]
						ifFalse: [ h printOn: aStream ]]].

	aStream nextPutAll: (m < 10 ifTrue: [':0'] ifFalse: [':']).
	m printOn: aStream.

	showSeconds ifTrue: [
		aStream nextPutAll: (s < 10 ifTrue: [':0'] ifFalse: [':']).
		(self nanoSecond = 0 or: [ showSecondsFraction not ])
			ifTrue: [s asInteger printOn: aStream]
			ifFalse: [(s + (self nanoSecond / Time nanosInSecond)) asFloat printOn: aStream]].

	hr24 ifFalse: [
		aStream nextPutAll: (h < 12 ifTrue: [' am'] ifFalse: [' pm']) ]! !

