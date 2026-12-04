'From Cuis7.9 [latest update: #8421] on 3 December 2026 at 4:37:43 pm'!

!ClassDescription methodsFor: 'organization' stamp: 'jmv 3/Dec/2026, 7:37:04 pm (UTC)'!
doLazyCategorization
	"Automatically categorize any methods in the #LazyCategorization category according
	to the method preamble. This is useful for code that was installed from libraries."

	organization ifNil: [ ^self ].
	(organization listAtCategoryNamed: #LazyCategorization) do: [ :sel | | cm |
		cm := self compiledMethodAt: sel.
		organization
			classify: sel
			under: (cm categoryAsSaved ifNil: [organization class defaultCategory])
			suppressIfDefault: false ].
	organization removeCategory: #LazyCategorization.! !


!CompiledMethod methodsFor: 'time stamp' stamp: 'jmv 3/Dec/2026, 7:33:26 pm (UTC)'!
categoryAsSaved
	"Answer the authoring time-stamp for the given method, retrieved from the sources or changes file.
	Answer the empty string if no time stamp is available.
	(Object compiledMethodAt: #printString) categoryAsSaved
	"

	CodeHistory current
		methodSourceAndMetadataFor: self historyPointer
		intoMethodDefinition: [ :methodSource :methodCategory :authorAndStampAsSaved :methodPropertiesString |
			^methodCategory ]
		methodRemoval: []
		priorReferenceInto: [:p |].! !


!Browser methodsFor: 'metaclass' stamp: 'jmv 3/Dec/2026, 7:37:37 pm (UTC)'!
setClassOrganizer
	"Install whatever organization is appropriate"

	| theClass |
	classOrganizer := nil.
	metaClassOrganizer := nil.
	selectedClassName ifNil: [^ self].	
	theClass := self selectedClass ifNil: [ ^self ].
	theClass doLazyCategorization.
	theClass class doLazyCategorization.
	classOrganizer := theClass organization.
	metaClassOrganizer := theClass class organization.! !


