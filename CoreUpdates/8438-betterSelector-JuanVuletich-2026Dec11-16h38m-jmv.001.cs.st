'From Cuis7.9 [latest update: #8436] on 11 December 2026 at 4:45:46 pm'!

!ChangeSet class methodsFor: 'change set to use' stamp: 'jmv 11/Dec/2026, 7:44:59 pm (UTC)'!
isInstallingPackage: aCodePackage

	^Installing = ('Install-', aCodePackage packageName)! !


!CodePackage methodsFor: 'accessing' stamp: 'CAP 18/Oct/2026, 12:16:21 am (UTC)'!
hasUnsavedChanges: aBoolean

	"Not during package install"
	(ChangeSet isInstallingPackage: self) ifFalse: [
		hasUnsavedChanges = aBoolean ifFalse: [
			hasUnsavedChanges := aBoolean.
			self triggerEvent: #dirtyFlagChanged ]]! !

!methodRemoval: ChangeSet class #isInstalling: stamp: 'jmv 11/Dec/2026, 7:45:15 pm (UTC)'!
ChangeSet class removeSelector: #isInstalling:!
