'From Cuis7.11 [latest update: #8456] on 26 December 2026 at 5:32:55 pm'!

!SystemDictionary methodsFor: 'snapshot and quit' stamp: 'CAP 26/Dec/2026, 8:32:33 pm (UTC)'!
assertCanWriteImage

	self canWriteImage ifFalse: [ self error: 'This image is read-only. File out your changes or save your packages.' ]! !

!SystemDictionary methodsFor: 'snapshot and quit' stamp: 'CAP 26/Dec/2026, 8:17:37 pm (UTC)'!
canWriteImage
	"Primitive. Answer whether the VM allows writing the image file.
	A VM without the SecurityPlugin has no way to disable it."

	<primitive: 'primitiveCanWriteImage' module: 'SecurityPlugin'>

	^true! !

!SystemDictionary methodsFor: 'snapshot and quit' stamp: 'CAP 26/Dec/2026, 8:17:37 pm (UTC)'!
disableImageWrite
	"Primitive. Ask the VM to reject writing the image file. It can not be enabled again until the VM is restarted."

	<primitive: 'primitiveDisableImageWrite' module: 'SecurityPlugin'>

	^self primitiveFailed! !


!SystemDictionary methodsFor: 'snapshot and quit' stamp: 'CAP 26/Dec/2026, 7:20:55 pm (UTC)'!
saveAndQuit
	"Save image and quit. No questions asked.
	Smalltalk saveAndQuit.
	"
	self assertCanWriteImage.
	ChangeSet zapAllChangeSets.
	self garbageCollect.
	^ self
		snapshot: true
		andQuit: true
		embedded: false
		clearAllClassState: false.! !

!SystemDictionary methodsFor: 'snapshot and quit' stamp: 'CAP 26/Dec/2026, 7:20:55 pm (UTC)'!
saveAndQuitAs: newName clearAllClassState: clearAllStateFlag
	"Save the image under a new name. Then quit.
	See senders."

	| newChangesName |

	self assertCanWriteImage.
	self currentChangesName ifNotNil: [ :oldChangesName |
		self closeSourceFiles. "so copying the changes file will always work"
		newChangesName := self fullNameForChangesNamed: newName.
		FileIOAccessor default copy: oldChangesName asFullFileEntry to: newChangesName asFullFileEntry.
		ChangesInitialFileSize ifNotNil: [
			oldChangesName asFullFileEntry appendStreamDo: [ :strm | strm truncate: ChangesInitialFileSize ]]].

	ChangeSet zapAllChangeSets.
	FontFamily releaseClassCachedState.
	self garbageCollect.
	self 
		changeImageNameTo: (self fullNameForImageNamed: newName);
		closeSourceFiles; openSourceFiles;  "so SNAPSHOT appears in new changes file"
		snapshot: true andQuit: true embedded: false clearAllClassState: clearAllStateFlag.! !

!SystemDictionary methodsFor: 'snapshot and quit' stamp: 'CAP 26/Dec/2026, 7:20:55 pm (UTC)'!
saveAndStayAs: newName clearAllClassState: clearAllStateFlag
	"Save the image under a new name. Don't quit.
	See senders."

	| newChangesName |

	self assertCanWriteImage.
	self currentChangesName ifNotNil: [ :oldChangesName |
		self closeSourceFiles. "so copying the changes file will always work"
		newChangesName := self fullNameForChangesNamed: newName.
		FileIOAccessor default copy: oldChangesName asFullFileEntry to: newChangesName asFullFileEntry.
		ChangesInitialFileSize ifNotNil: [
			oldChangesName asFullFileEntry appendStreamDo: [ :strm | strm truncate: ChangesInitialFileSize ]]].

	ChangeSet zapAllChangeSets.
	self garbageCollect.
	self 
		changeImageNameTo: (self fullNameForImageNamed: newName);
		closeSourceFiles; openSourceFiles;  "so SNAPSHOT appears in new changes file"
		snapshot: true andQuit: false embedded: false clearAllClassState: clearAllStateFlag.! !

!SystemDictionary methodsFor: 'snapshot and quit' stamp: 'CAP 26/Dec/2026, 7:20:55 pm (UTC)'!
saveAs: newName clearAllClassState: clearAllStateFlag
	"Save the image under a new name. Don't quit.
	Note: newName must be different from current name.
	See senders."

	| newChangesName |

	self assertCanWriteImage.
	self currentChangesName ifNotNil: [ :oldChangesName |
		self closeSourceFiles. "so copying the changes file will always work"
		newChangesName := self fullNameForChangesNamed: newName.
		FileIOAccessor default copy: oldChangesName asFullFileEntry to: newChangesName asFullFileEntry.
		ChangesInitialFileSize ifNotNil: [
			oldChangesName asFullFileEntry appendStreamDo: [ :strm | strm truncate: ChangesInitialFileSize ]]].

	ChangeSet zapAllChangeSets.
	self garbageCollect.
	self 
		changeImageNameTo: (self fullNameForImageNamed: newName);
		closeSourceFiles; openSourceFiles;  "so SNAPSHOT appears in new changes file"
		snapshot: true andQuit: false embedded: false clearAllClassState: clearAllStateFlag.! !

!SystemDictionary methodsFor: 'snapshot and quit' stamp: 'CAP 26/Dec/2026, 7:20:55 pm (UTC)'!
saveImage
	"Save image. Don't quit. No questions asked.
	Smalltalk saveImage.
	"
	self assertCanWriteImage.
	ChangeSet zapAllChangeSets.
	self garbageCollect.
	^ self
		snapshot: true
		andQuit: false
		embedded: false
		clearAllClassState: false.! !

!SystemDictionary methodsFor: 'snapshot and quit' stamp: 'CAP 26/Dec/2026, 7:20:55 pm (UTC)'!
saveStableRelease
	"Save the image/changes using the next release version number."
	"
	Smalltalk saveStableRelease
	"
	| versionMajor versionMinor previousValue |

	self assertCanWriteImage.
	versionMajor := 7.
	versionMinor := 10.
	SystemVersion newVersionMajor: versionMajor versionMinor: versionMinor.
	"While condensing sources, convert all variable assignment to ANSI Smalltalk form, i.e. :="
	previousValue := Preferences at: #fileOutANSIassignment.
	Preferences at: #fileOutANSIassignment put: true.
	self condenseSources: SystemVersion current versionString.
	Preferences at: #fileOutANSIassignment put: previousValue.
	self setDefaultGCParameters.

	(self filenameForUpdatedImage: false) ifNotNil: [ :newName |
		Preferences at: #saveReleaseOptionsInWorldMenu put: false.
		SystemVersion current beStableRelease.
		"Try to clear all user state, including all class vars, preferences, etc"
		self saveAndStayAs: newName clearAllClassState: true ].! !

!SystemDictionary methodsFor: 'snapshot and quit' stamp: 'CAP 26/Dec/2026, 7:20:55 pm (UTC)'!
snapshot: save andQuit: quit embedded: embeddedFlag clearAllClassState: clearAllStateFlag
	"This is the main method for image save and / or quit.
	See senders."
	"WARNING: Current process will be killed. UI Process will be restarted"
	"Mark the changes file and close all files as part of #processShutdownList.
	If save is true, save the current state of this Smalltalk in the image file.
	If quit is true, then exit to the outer OS shell.
	The latter part of this method runs when resuming a previously saved image. This resume logic
	checks for a document file to process when starting up."
	"
	To test the full cleanup and startup procedures, evaluate:
		Smalltalk snapshot: false andQuit: false embedded: false clearAllClassState: true

	To test the cleanup done when saving the image, evaluate:
		Smalltalk snapshot: false andQuit: false embedded: false clearAllClassState: false
	"
	| activeProc |

	save ifTrue: [ self assertCanWriteImage ].
	"If it is just about quitting, do it the simpler way."
	save not & quit ifTrue: [
		self quit.
		"Execution doesn't reach this point"
		^self ].
	
	self logSnapshot: save andQuit: quit.
	clearAllStateFlag ifTrue: [
		TranscriptWindow allInstancesDo: [ :each |
			each isInWorld ifTrue: [ each delete.]].
		UISupervisor ui tearDownDesktop.
		Transcript logToFile: false ].
	"These could be moved to some #shutDown"
	self stopLowSpaceWatcher.
	ProcessorScheduler stopBackgroundProcess.
	"Be sure all unreferenced objects are finalized as approriate.
	Do this again later, as close to the snapshot / quit primitive as possible."
	self garbageCollect.
	EphemeronFinalizationProcess ensureFinalizationComplete.
	EphemeronFinalizationProcess stopFinalizationProcess.
	activeProc := Processor activeProcess.
[
	| isARealStartup guiRootObject guiRootObjectClass userBaseDirectory |
	"Stuff needed to relaunch UI on startup"
	guiRootObjectClass := UISupervisor ui class.
	"Replace with this to create a new world at startup after 'saveAsNewVersion'"
	guiRootObject := clearAllStateFlag ifFalse: [ UISupervisor ui ].

	UISupervisor stopUIProcess.
	activeProc isTerminated ifFalse: [ activeProc terminate ].
	guiRootObject ifNotNil: [ guiRootObject releaseCachedState ].
	clearAllStateFlag ifTrue: [
		Processor processesDo: [ :p |
			(p name = 'Formerly: Morphic UI') ifTrue: [ p terminate ]]].
	MorphicCanvas allSubInstancesDo: [ :c |
		c nilState ].
	self processShutDownList: quit.

	"Clean Globals"
	userBaseDirectory := DirectoryEntry userBaseDirectory.
	self at: #Sensor put: nil.
	self closeSourceFiles.
	self at: #SourceFiles put: nil.
	self allClassesDo: [ :cls |
		cls releaseClassCachedState ].
	clearAllStateFlag ifTrue: [
		self allClassesDo: [ :cls |
			cls releaseClassState ].
		"Usually we set it during startup, in #readAndApplyUserPrefs"
		Utilities clearAuthor ].
	"To keep cleaning stuff that shouldn't be saved..."
	clearAllStateFlag ifTrue: [
		Transcript clear.
		"Enable this call to actually see the image clean report."
		false ifTrue: [self printStuffToCleanOnImageSave]].
	(Cursor cursorAt: #writeCursor) activateCursor.
	"The snapshot primitive will run a GC, but any detected Ephemeron will not be finalized, and the finalization
	queue will be cleared by the VM both in running and snapshotted image. This means they will never be finalized.
	To avoid that, just before snapshot, do a GC.
	We also need to do #mournAllPending because TheFinalizationProcess has been already stopped.
	Repeat this until no further Ephemerons are to be processed."
	[
		self garbageCollect.
		EphemeronFinalizationProcess mournAllPending ] whileFalse.
	"Do image save & quit as apropriate"
	isARealStartup := false.
	save ifTrue: [
		"The snapshot primitive answers false if it was just called to do the snapshot.
		But image startup is resumed by returning (again) from the primitive, but this time answering true.
		nil means saving image failed."
		isARealStartup := embeddedFlag
			ifTrue: [ self snapshotEmbeddedPrimitive ]
			ifFalse: [ self snapshotPrimitive ]].
	quit & (isARealStartup == false) ifTrue: [
		self quitPrimitive ]. "Don't quit on nil (image save failed)"

	isARealStartup == true
		ifTrue: [
			DoingStartup := true ]
		ifFalse: [
			"Keep current #userBaseDirectory unless a real startup"
			DirectoryEntry setUserBaseDirectory: userBaseDirectory ].

	"Here, startup begins!! (isARealStartup might be nil)"
	self logStartupDebugAid: 'To #initClassCachedState'.
	self allClassesDo: [ :cls | cls initClassCachedState ].
	self logStartupDebugAid: 'To #doStartUp:'.
	self doStartUp: isARealStartup == true.
	"Some command line arguments need to be processed before starting the UI"
	self readCommandLineArguments.
	isARealStartup == true ifTrue: [
		self processCommandLineArguments: true ].
	"Recreate Global names"
	self at: #Sensor put: nil.
	self at: #SourceFiles put: (Array new: 2).
	isARealStartup == true
		ifTrue: [
			self logStartupDebugAid: 'To #readAndApplyUserPrefs'.
			self readAndApplyUserPrefs ].
	self logStartupDebugAid: 'To #openSourceFiles'.
	self openSourceFiles.
	self processStartUpList: isARealStartup.
	isARealStartup == true ifTrue: [
		self setStartupStamp ].
	self logStartupDebugAid: 'To #spawnNewMorphicProcessFor: ', guiRootObject printString.
	UISupervisor spawnNewMorphicProcessFor: (guiRootObject ifNil: [ guiRootObject := guiRootObjectClass newWorld ]).
	isARealStartup == true
		ifTrue: [
			self logStartupDebugAid: 'To #checkIfAlreadyRunningOrStoppedNoExit'.
			self checkIfAlreadyRunningOrStoppedNoExit.
			self assureStartupStampLogged ].
	clearAllStateFlag ifTrue: [
		UISupervisor whenUIinSafeState: [
			self logStartupDebugAid: 'To #recreateDefaultDesktop'.
			guiRootObject recreateDefaultDesktop; restoreDisplay ]]
	ifFalse: [
		UISupervisor whenUIinSafeState: [
			self logStartupDebugAid: 'To #restoreDisplay'.
			guiRootObject restoreDisplay ]].
	"It is needed to do this at least once on MacVMs, where it may not be needed later.
	For instance #forceToScreen: is usually not called in #displayWorldOn: if running on Mac."
	Display forceToScreen.
	isARealStartup == true
		ifTrue: [
			"If system is coming up (VM and image just started)"
			UISupervisor whenUIinSafeState: [
				self logStartupDebugAid: 'To #processCommandLineArguments'.
				"Some command line arguments need to be processed after the UI is up, and in the UI process"
				self processCommandLineArguments: false.
				DoingStartup := false.
				self logStartupDebugAid: 'To #launchApp'.
				AppLauncher launchApp ]]
		ifFalse: [
			"If we are just saving the image"
			UISupervisor whenUIinSafeState: [
				self logStartupDebugAid: 'To #readAndApplyUserPrefs'.
				self readAndApplyUserPrefs ]].
	"Now it's time to raise an error"
	isARealStartup ifNil: [ self logStartupError: 'Failed to write image file (disk full?)' ]
]
	forkAt: Processor timingPriority - 1
	named: 'Startup process'.
! !

!SystemDictionary methodsFor: 'snapshot and quit' stamp: 'CAP 26/Dec/2026, 7:20:55 pm (UTC)'!
snapshot: save andQuit: quit withExitCode: exitCode
	"Alternative method for image save and / or quit.
	This method is useful for creating images that resume an ongoing process, for instance
	for debugging purposes.
	It is also close to the related methods in Squeak, and different from
		#snapshot:andQuit:embedded:clearAllClassState:
	that is meant for saving 'clean', general purpose images."
	"Mark the changes file and close all files as part of #processShutdownList.
	If save is true, save the current state of this Smalltalk in the image file.
	If quit is true, then exit to the outer OS shell.
	If exitCode is not nil, then use it as exit code.
	The latter part of this method runs when resuming a previously saved image."
	"
	To test, evaluate: (warning, this saves the image and exits!!)
		{DateAndTime now. 'before toto'} print.
		Smalltalk snapshot: true andQuit: true withExitCode: 42.
		{DateAndTime now. 'after toto'} print.
	"

	| isARealStartup |

	save ifTrue: [ self assertCanWriteImage ].
	"If it is just about quitting, do it the simpler way."
	save not & quit ifTrue: [
		self quit.
		"Execution doesn't reach this point"
		^self ].

	self logSnapshot: save andQuit: quit.
	
	"Be sure all unreferenced objects are finalized as approriate.
	Do this again later, as close to the snapshot / quit primitive as possible."
	self garbageCollect.
	EphemeronFinalizationProcess ensureFinalizationComplete.
	EphemeronFinalizationProcess stopFinalizationProcess.

	self processShutDownList: quit.	
	self closeSourceFiles.
	(Cursor cursorAt: #writeCursor) activateCursor.
	"The snapshot primitive will run a GC, but any detected Ephemeron will not be finalized, and the finalization
	queue will be cleared by the VM both in running and snapshotted image. This means they will never be finalized!!
	To avoid that, just before snapshot, do a GC.
	We also need to do #mournAllPending because TheFinalizationProcess has been already stopped.
	Repeat this until no further Ephemerons are to be processed."
	[
		self garbageCollect.
		EphemeronFinalizationProcess mournAllPending ] whileFalse.

	"Do image save & quit as apropriate"
	isARealStartup := false.
	save ifTrue: [
		"The snapshot primitive answers false if it was just called to do the snapshot.
		But image startup is resumed by returning (again) from the primitive, but this time answering true.
		nil means saving image failed"
		isARealStartup := self snapshotPrimitive ].
	
	quit & (isARealStartup == false) ifTrue: [
		exitCode
			ifNil: [ self quitPrimitive ]
			ifNotNil: [ self quitPrimitive: exitCode ]
		]. "Don't quit on nil (image save failed)"

	isARealStartup == true
		ifTrue: [ DoingStartup := true ].

	"Here, startup begins!! (isARealStartup might be nil)"
	self doStartUp: isARealStartup == true.
	self openSourceFiles.
	self processStartUpList: isARealStartup.
	isARealStartup == true
		ifTrue: [ self setStartupStamp ].
	isARealStartup == true
		ifTrue: [ self assureStartupStampLogged ].
	"It is needed to do this at least once on MacVMs, where it may not be needed later.
	For instance #forceToScreen: is usually not called in #displayWorldOn: if running on Mac."
	Display forceToScreen.
	DoingStartup := false.! !

!SystemDictionary methodsFor: 'startup' stamp: 'CAP 26/Dec/2026, 7:56:41 pm (UTC)'!
displayCommandLineUsageOn: aStream
	"Display command line usage on standard out."

	[ aStream
		nextPutAll: 'Command line options:'; newLine;
		nextPutAll: '  -h Display this help message and quit'; newLine;
		nextPutAll: '  -v Display the system information, containing the version and quit'; newLine;
		nextPutAll: '  -q Just quit'; newLine;
		nextPutAll: '  -e Do not ignore exceptions during startup, but open a Debugger'; newLine;
		nextPutAll: '  -u Install available updates from CoreUpdates directory'; newLine;
		nextPutAll: '  -ro Start the image read-only'; newLine;
		nextPutAll: '  -r <feature> Require <feature>. Find and install a Cuis package file supplying it.'; newLine;
		nextPutAll: '  -d <code> Evaluate code. <code> must be a Smalltalk expression in double quotes. (No comments allowed)'; newLine;
		nextPutAll: '  -s <scriptFile> The file must contain a valid Smalltalk expression. Compile and evaluate it.'; newLine;
		nextPutAll: '  -l <codeFile> File in Smalltalk code. The file must be a valid ChangeSet file.'; newLine;
		nextPutAll: '  -ud <directory> Set User Directory to be <directory>'; newLine;
		nextPutAll: '  -udIsBase Set User Directory to be Cuis Base directory'; newLine;
		nextPutAll: '  -- end of options; stop processing options'; newLine;
		newLine;
		nextPutAll: 'Arguments for scripts, code files, packages (and <code>):'; newLine;
		nextPutAll: '  are available in ''Smalltalk startUpScriptArguments'''; newLine;
		newLine;
		nextPutAll: 'Multiple options:'; newLine;
		nextPutAll: '  any option can be passed multiple times'; newLine;
		flush ]
	on: UnhandledError
	do: [ :exception | exception return ].! !

!SystemDictionary methodsFor: 'startup' stamp: 'CAP 26/Dec/2026, 7:09:27 pm (UTC)'!
processInitialCommandLineOption: optionString optionArgument: optionArgument
	"
	A possible example:
Squeak.app/Contents/MacOS/Squeak Cuis-Smalltalk-Dev/Cuis6.0-????.image -h
Squeak.app/Contents/MacOS/Squeak Cuis-Smalltalk-Dev/Cuis6.0-????.image -v
Squeak.app/Contents/MacOS/Squeak Cuis-Smalltalk-Dev/Cuis6.0-????.image -q
	"

	optionString caseOf: {
		[ '-h' ] -> [
			self displayCommandLineUsageOn: StdIOWriteStream stdout.
			self quit ].

		[ '-v' ] -> [ 
			self displaySystemInformationStringOn: StdIOWriteStream stdout.
			self quit ].

		[ '-q' ] -> [ self quit ].

		[ '-ro' ] -> [ self disableImageWrite ].

		[ '-ud' ] -> [
			DirectoryEntry setUserBaseDirectory: optionArgument asDirectoryEntry ].

		[ '-udIsBase' ] -> [ DirectoryEntry setUserBaseDirectoryAsCuisBase ].
	}
	otherwise: [].! !


!TheWorldMenu methodsFor: 'construction' stamp: 'CAP 26/Dec/2026, 8:17:18 pm (UTC)'!
buildWorldMenu
	"Build the menu that is put up when the screen-desktop is clicked on"

	| saveSelectors |

	saveSelectors := #(saveImage saveAs saveAndQuit saveStableRelease saveRollingReleaseAndQuit).

	^(DynamicMenuBuilder
		buildTitled: DynamicMenuBuilder noTitle
		targeting: self
		collectingMenuOptionsWith: #worldMenuOptions
		changingThemWith: [ :options |
			Smalltalk canWriteImage ifFalse: [
				options removeAllSuchThat: [ :option | saveSelectors includes: (option at: #selector) ]]])
		addStayUpIcons;
		addTitle: 'World';
		yourself! !

