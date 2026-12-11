'From Cuis7.9 [latest update: #8436] on 11 December 2026 at 5:01:14 pm'!

!SystemDictionary methodsFor: 'sources, change log' stamp: 'jmv 11/Dec/2026, 7:59:43 pm (UTC)'!
forceChangesToDisk
	"Just flush the buffer and trust the OS to do its job."

	"Expensive and not worth doing, esp. in Windows with antivirus active, when installing large packages"
	ChangeSet installOrTestRun ifFalse: [
		SourceFiles second ifNotNil: [ :changes |
			changes isFileStream ifTrue: [ changes flush ]]].! !


!CodePackage class methodsFor: 'packages access' stamp: 'jmv 11/Dec/2026, 7:59:52 pm (UTC)'!
maybeCreatePackageForSystemCategory: newSystemCategory
	"If newSystemCategory doesn't belong in an existing system category or package,
	create a new package for it."

	| inferredPackageName |
	ChangeSet installOrTestRun ifFalse: [
		inferredPackageName := newSystemCategory copyUpTo: $-.
		(SystemOrganization hasAnyCategoriesSuchThat: [ :eachCat |
			(inferredPackageName = eachCat) or: [
				inferredPackageName, '-*' match: eachCat ]]) ifFalse: [
					"{CodePackage. #named:. inferredPackageName. #createIfAbsent:. true. #registerIfNew:. true} print."
					CodePackage named: inferredPackageName createIfAbsent: true registerIfNew: true.
					]].! !


!ChangeSet class methodsFor: 'change set to use' stamp: 'jmv 11/Dec/2026, 8:00:12 pm (UTC)'!
changeSetForBaseSystem

	| csName numberToUse |
	self installOrTestRun
		ifFalse: [
			numberToUse := self currentBaseCSNumber.
			AllChangeSets
				detect: [ :any | any name beginsWith: (ChangeSet baseSystemPrefixFor: numberToUse) ]
				ifFound: [ :existing | ^existing ]
				ifNone: [
					csName := (self baseSystemNameFor: numberToUse),
						(String streamContents: [ :strm | DateAndTime now filenamishPrintOn: strm ]).
					^ChangeSet existingOrNewChangeSetNamed: csName forBaseSystem: true ]]

		ifTrue: [
			csName := 'Affects-BaseSystem--', Installing.
			^ChangeSet existingOrNewChangeSetNamed: csName forBaseSystem: false
			"Changes are for the base system, but are not user's own changes..." ].! !

!ChangeSet class methodsFor: 'change set to use' stamp: 'jmv 11/Dec/2026, 8:00:23 pm (UTC)'!
changeSetForPackage: aCodePackage
	| csName |
	aCodePackage ifNil: [ ^ self changeSetForBaseSystem ].
	^self installOrTestRun
		ifFalse: [
			ChangeSet existingOrNewChangeSetForPackage: aCodePackage ]
		ifTrue: [
			csName := Installing = ('Install-' , aCodePackage packageName)
				ifTrue: [ Installing ]
				ifFalse: [ 'Affects-' , aCodePackage packageName, '--' , Installing ].
			ChangeSet
				existingOrNewChangeSetNamed: csName
				forBaseSystem: false ]! !


!Utilities class methodsFor: 'identification' stamp: 'jmv 11/Dec/2026, 8:00:37 pm (UTC)'!
authorInitials
	"Answer the initials to be used to identify the current code author.  "
	"
	Utilities clearAuthor; authorInitials
	"
	ChangeSet installOrTestRun ifTrue: [
		^ ChangeSet installingString ].

	[(Preferences at: #authorInitials) isEmpty]
		whileTrue: [self setAuthor].
	^ Preferences at: #authorInitials! !

