'From Cuis7.9 [latest update: #8436] on 11 December 2026 at 4:56:38 pm'!

!ChangeSet class methodsFor: 'change set to use' stamp: 'jmv 11/Dec/2026, 7:55:53 pm (UTC)'!
installingChangeSet: fileName do: aBlock

	| currentCS currentCSNumber newHighestUpdate |
	Installing := 'Install-', fileName.
	aBlock ensure: [ Installing := nil ].
	
	"We avoiding doing this at each method install. Do it after all of them."
	Smalltalk forceChangesToDisk.

	SystemVersion current registerUpdate: fileName.
	newHighestUpdate :=  SystemVersion current highestUpdate.

	currentCSNumber := self currentBaseCSNumber.
	currentCS := self changeSetForBaseSystem.
	currentCS isEmpty ifTrue: [
		ChangeSet removeChangeSet: currentCS.
		currentCSNumber > newHighestUpdate ifFalse: [
			CurrentBaseCSNumber := newHighestUpdate + 1 ]].! !

!ChangeSet class methodsFor: 'change set to use' stamp: 'jmv 11/Dec/2026, 7:55:38 pm (UTC)'!
installingPackage: packageName do: aBlock

	Installing := 'Install-', packageName.
	aBlock ensure: [ Installing := nil ].
	
	"We avoiding doing this at each method install. Do it after all of them."
	Smalltalk forceChangesToDisk.! !


!ChangeSet class methodsFor: 'services' stamp: 'jmv 11/Dec/2026, 7:56:15 pm (UTC)'!
install: aFileEntry
	"File in the entire contents of the file specified by the name provided.
	Do not affect the user change sets, store changes in separate one"

	ChangeSet installingChangeSet: aFileEntry name do: [ self fileIn: aFileEntry ].
	(Preferences at: #transcriptLogVerbose) ifTrue: [
		('Installed ChangeSet: ', aFileEntry name) print]! !


!CodePackageFile methodsFor: 'services' stamp: 'jmv 11/Dec/2026, 7:56:06 pm (UTC)'!
install
	"Create, install and answer a (sub)instance of CodePackage
	Replace all existing code in the possibly existing CodePackage, removing any code that is not included in us."
	| localName newCodePackage pckClass currentCS |

	localName := self name.
	ChangeSet installingPackage: packageName do: [
		"This change set will capture a possible class definition for a subclass of CodePackage.
		If it only has that, then remove it after package install.
		One example needing this is 'Color-Extras.pck.st'"
		currentCS := ChangeSet changeSetForBaseSystem.
		currentCS isEmpty ifFalse: [ currentCS := nil ].
		pckClass := CodePackage.
		classes do: [ :ee |
			(ee hasDefinition and: [ee superclassName = 'CodePackage']) ifTrue: [
				((self packageName asIdentifier: true), 'Package') = ee name ifTrue: [
					ee fileInDefinitionAndMetaclass.
					pckClass := Smalltalk at: ee name ]]].
		newCodePackage := pckClass
			named: packageName
			createIfAbsent: true
			registerIfNew: true.
		newCodePackage
			fullFileName: fullName;
			sourceSystem: sourceSystem;
			description: description;
			featureSpec: featureSpec.

		fullName asFullFileEntry readStreamDo: [ :stream | stream fileInAnnouncing: 'Installing ', localName, '...' ].
		methodsToRemove do: [ :methodReference | methodReference actualClass removeSelector: methodReference selector ].
		classesToRemove do: [ :className | (Smalltalk at: className) removeFromSystem ].
		currentCS ifNotNil: [ ChangeSet removeChangeSet: currentCS ]].

	newCodePackage hasUnsavedChanges: false; triggerEvent: #dirtyFlagChanged.
	DataStream initialize. "Just in case"
	"If we are installing an already installed package, zap the change set with possible changes done, 
	as they are irrelevant now: we have the package from disk"
	ChangeSet removeChangeSet: (ChangeSet existingOrNewChangeSetForPackage: newCodePackage).
	(Preferences at: #transcriptLogVerbose) ifTrue: [
		Transcript newLine; show: 'Package ', packageName, ' successfully installed'; newLine.
		Smalltalk cleanOutUndeclared.
		Undeclared notEmpty ifTrue: [
			('Undeclared: ', Undeclared printString) print ]].
	^newCodePackage! !

