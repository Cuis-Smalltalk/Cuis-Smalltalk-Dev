'From Cuis7.11 [latest update: #8454] on 22 December 2026 at 4:18:52 pm'!

!SystemChangeNotifier methodsFor: 'system triggers' stamp: 'jmv 22/Dec/2026, 5:58:57 pm (UTC)'!
codeInstalled
	"Some code was installed.
	Browsers need updating.
	ChangeSets don't need to be notified."

	self
		triggerEvent: #codeInstalled! !


!BrowserWindow methodsFor: 'updating' stamp: 'jmv 22/Dec/2026, 6:34:59 pm (UTC)'!
updateListsAndCodeNow
	"All code windows receive this message on any code change in the system"
	model setClassOrganizer.
	super updateListsAndCodeNow.! !


!ClassDescription methodsFor: 'organization' stamp: 'jmv 22/Dec/2026, 7:18:49 pm (UTC)'!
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
		organization removeEmptyCategories ].! !


!Browser methodsFor: 'metaclass' stamp: 'jmv 22/Dec/2026, 7:16:08 pm (UTC)'!
setClassOrganizer
	"Install whatever organization is appropriate"

	| theClass |
	classOrganizer := nil.
	metaClassOrganizer := nil.
	selectedClassName ifNil: [^ self].	
	theClass := self selectedClass ifNil: [
		selectedClassName := nil.
		^self ].
	theClass doLazyCategorization.
	theClass class doLazyCategorization.
	classOrganizer := theClass organization.
	metaClassOrganizer := theClass class organization.
	
	selectedMessageCategory = self categoryOfCurrentMethod
		ifFalse: [ "Select the '--all--' category"
			self messageCategoryListIndex: 1 ].! !


!CodeWindow methodsFor: 'initialization' stamp: 'jmv 22/Dec/2026, 5:57:11 pm (UTC)'!
model: anObject
	"Set my model and make me me a dependent of the given object.
	Note: The implementors of the sent messages must check if they are still 'alive'. The usual
	way is asking `owner ifNotNil: [ do stuff ]`.
	The reason is that the receiver (i.e. the CodeWindow) may be already closed, and
	without a model, although not yet garbage collected, when the message gets dispatched"

	super model: anObject.

	"Avoid double registration"
	SystemChangeNotifier uniqueInstance removeActionsWithReceiver: self.
	SystemChangeNotifier uniqueInstance
		when: #classAdded send: #classAdded: to: self;
		when: #classCommented send: #updateListsAndCode to: self;
		when: #classDefinitionChanged send: #updateListsAndCode to: self;
		when: #classRecategorized send: #updateListsAndCode to: self;
		when: #classRemoved send: #updateListsAndCode to: self;
		when: #classRenamed send: #classRenamed:from:to:inCategory: to: self;
		when: #classReorganized send: #updateListsAndCode to: self;
		when: #methodAddedInProtocolTimeStamp send: #updateListsAndCode to: self;
		when: #methodChanged send: #updateListsAndCode to: self;
		when: #methodRemoved send: #updateListsAndCode to: self;
		when: #selectorRecategorized send: #updateListsAndCode to: self;
		when: #codeInstalled send: #updateListsAndCode to: self.! !

