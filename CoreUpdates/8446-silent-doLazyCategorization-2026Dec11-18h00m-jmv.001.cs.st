'From Cuis7.9 [latest update: #8441] on 11 December 2026 at 6:02:38 pm'!

!ClassDescription methodsFor: 'organization' stamp: 'jmv 11/Dec/2026, 9:02:19 pm (UTC)'!
doLazyCategorization
	"Automatically categorize any methods in the #LazyCategorization category according
	to the method preamble. This is useful for code that was installed from libraries."

	organization ifNil: [ ^self ].
	SystemChangeNotifier uniqueInstance doSilently: [
		(organization listAtCategoryNamed: #LazyCategorization) do: [ :sel | | cm |
			cm := self compiledMethodAt: sel.
			organization
				classify: sel
				under: (cm categoryAsSaved ifNil: [organization class defaultCategory])
				suppressIfDefault: false ].
		organization removeCategory: #LazyCategorization ].! !

