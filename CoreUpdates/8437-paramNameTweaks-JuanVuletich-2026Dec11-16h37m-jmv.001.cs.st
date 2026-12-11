'From Cuis7.9 [latest update: #8436] on 11 December 2026 at 4:38:11 pm'!

!Feature methodsFor: 'accessing' stamp: 'CAP 18/Oct/2026, 12:22:21 am (UTC)'!
version: aSemanticVersion

	aSemanticVersion hasWildcards ifTrue: [
		^self error: 'A package version can not have wildcards: ', aSemanticVersion printString ].
	version := aSemanticVersion.! !

!Feature methodsFor: 'initialization' stamp: 'CAP 15/Oct/2026, 8:12:54 pm (UTC)'!
name: aName version: aSemanticVersion

	name     := aName.
	version  := aSemanticVersion.! !


!Feature class methodsFor: 'instance creation' stamp: 'CAP 15/Oct/2026, 8:09:45 pm (UTC)'!
name: aName version: aSemanticVersion

	^​ self new name: aName asSymbol version: aSemanticVersion! !


!FeatureRequirement class methodsFor: 'instance creation' stamp: 'CAP 18/Oct/2026, 10:39:20 pm (UTC)'!
name: aName version: aSemanticVersion
	"Ask for a specific version, up to any later one within its major"

	^self name: aName minVersion: aSemanticVersion maxVersion: aSemanticVersion anyMinor! !

