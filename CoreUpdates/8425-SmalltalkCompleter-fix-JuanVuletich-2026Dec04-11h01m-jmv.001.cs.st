'From Cuis7.9 [latest update: #8424] on 4 December 2026 at 11:02:09 am'!

!Symbol class methodsFor: 'access' stamp: 'jmv 4/Dec/2026, 1:51:45 pm (UTC)'!
thatStartsCaseSensitive: leadingCharacters
	"Same as thatStarts:skipping: but caseSensitive"
	"Note: Only answers symbols for which there is some implementor"
	| size firstMatch key |

	"Use optimized implementation if possible,"
	Smalltalk at: #SmalltalkCompleter ifPresent: [ :cls |
		(cls thatStartsCaseSensitive: leadingCharacters) ifNotNil: [ :found | ^found ]].

	size := leadingCharacters size.
	size = 0 ifTrue: [^#''].
	firstMatch := leadingCharacters at: 1.
	size > 1 ifTrue: [ key := leadingCharacters copyFrom: 2 to: size ].
	self allSymbolTablesDo: [ :each |
			each size >= size ifTrue: [
				((each at: 1) == firstMatch and: [
					key == nil or: [
						(each findString: key startingAt: 2 caseSensitive: true) = 2]])
							ifTrue: [
								(Smalltalk isThereAnImplementorOf: each) ifTrue: [
									^each]]]].
	^nil! !

!Symbol class methodsFor: 'services' stamp: 'jmv 4/Dec/2026, 2:00:12 pm (UTC)'!
hasInternedAndImplemented: aString
	"Answer with false if aString hasnt been interned (into a Symbol), 
	or if there are no implementors of the selector."

	| internedSymbol |
	internedSymbol := nil.
	(self hasInterned: aString ifTrue: [ :sym | internedSymbol := sym ]) ifFalse: [
		^ false ].

	"Use optimized implementation if possible,"
	Smalltalk at: #SmalltalkCompleter ifPresent: [ :cls | 
		(cls isThereAnImplementorOf: internedSymbol)
			ifTrue: [ ^true ]].

	^Smalltalk isThereAnImplementorOf: internedSymbol! !

!Symbol class methodsFor: 'services' stamp: 'jmv 23/Mar/2011, 8:44:00 pm (UTC)'!
hasInternedAndImplementedOrReferenced: aString
	"Answer with false if aString hasnt been interned (into a Symbol), 
	or if there are no implementors of the selector."

	^self hasInterned: aString and: [ :symbol |
		(Smalltalk isThereAnImplementorOf: symbol) or: [
			Smalltalk isThereAReferenceTo: symbol ]]! !


!SmalltalkCompleter class methodsFor: 'services' stamp: 'jmv 4/Dec/2026, 1:57:35 pm (UTC)'!
isThereAnImplementorOf: aSymbol
	"Note: It is entirely possible that there are implementors that are not in our Selectors trie.
	This happens, for instance, when installing Smalltalk Libraries.
	Use the implementation at SystemDictionary as fallback. See senders."

	| answer |
	self protected: [
		answer := Selectors includesKey: aSymbol ].
	^answer! !

!SmalltalkCompleter class methodsFor: 'services' stamp: 'jmv 4/Dec/2026, 1:58:09 pm (UTC)'!
thatStartsCaseSensitive: prefix
	"Note: It is entirely possible that there are implementors that are not in our Selectors trie.
	This happens, for instance, when installing Smalltalk Libraries.
	Use the implementation at Symbol as fallback. See senders."
	
	self protected: [
		Selectors forPrefix: prefix keysAndValuesDo: [ :key :value | ^key ] ].
	^nil! !

