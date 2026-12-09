'From Cuis7.9 [latest update: #8428] on 9 December 2026 at 3:32:10 pm'!

!Encoder class reorganize!
('encoding' doItInContextName)
!


!Year reorganize!
('squeak protocol' daysInMonth daysInYear printOn:)
('public protocol' yearNumber)
('double dispatching' subtractFrom: subtractYear:)
!


!ProgressInitiationException class reorganize!
('examples and tests' testInnermost testWith testWithAdditionalInfo testWithout)
('signaling' display:at:from:to:during:)
!


!BlockClosure reorganize!
('accessing' argumentCount capturedValues copiedValueAt: endpc home isBlock method numArgs numCopiedValues outerContext outerContextsDo: receiver size startpc)
('controlling' repeat repeatWithGCIf: whileFalse whileFalse: whileNil: whileNotNil: whileTrue whileTrue:)
('debugger access' sender)
('error handling' handles: numArgsError:)
('evaluating' bench durationToRun ifError: microsecondsToRun millisecondsToRun millisecondsToRunWithoutGC timeToRun value value: value:value: value:value:value: value:value:value:value: valueAt: valueNoContextSwitch valueNoContextSwitch: valueWithArguments: valueWithExit valueWithPossibleArgs: valueWithPossibleArgument: valueWithPossibleArgument:and: valueWithin:onTimeout:)
('events-support' asMinimalRepresentation isReceiverOrAnyArgumentGarbage)
('exceptions' assert ensure: ifCurtailed: on:do: on:do:on:do: on:do:on:do:on:do: onDNU:do:)
('initialization' outerContext:startpc:numArgs:copiedValues:)
('lambda calculus' curried withFirstArg:)
('objects from disk' asSerializable objectForDataStream:)
('printing' decompile printOn: printStack: storeOn:)
('scheduling' asContext fork forkAndWait forkAt: forkAt:named: forkNamed: newProcess newProcessForDebugging newProcessWith:)
('services' timeProfile)
('system simulation' simulateValueWithArguments:caller:)
('testing' hasNonLocalReturn isCleanClosure isClosure isDead pushesSelf readsReceiverIvar sendsToSuper writesReceiverIvar)
('private' asContextWithSender: copyForSaving grabProcessor grabProcessorFor:onTimeout: grabProcessorOnlyFor: reentrant valueAndWaitWhileUnwinding: valueEnsured valueUnpreemptively)
!


!WorldMorph reorganize!
('accessing' averagedMSperCycle requestedCyclePause)
('alarms' addAlarm:withArguments:for:at: adjustAlarmTimes: alarmSortBlock removeAlarm:for: triggerAlarmsBefore:)
('caching' releaseCachedState)
('canvas' mainCanvas mainCanvas: recordDamagedRect:for: setupCanvas setupNewCanvasAndEngine)
('change reporting' addedMorph: invalidateDisplayRect:for:)
('classification' isWorldMorph)
('default desktop' recreateDefaultDesktop tearDownDesktop)
('drawing' displayWorldOn: drawOn:)
('dropping/grabbing' allowsFilesDrop dropFiles:)
('errors on draw' addKnownFailing: isKnownFailing: removeAllKnownFailing removeKnownFailing:)
('event handling' wantsWindowEvent:)
('events' click:localPosition: windowEvent:)
('geometry' basicDisplayBounds extentChanged: externalizeBoundsToWorld: externalizeDistanceToWorld: externalizeToWorld: internalizeDistanceFromWorld: internalizeFromWorld: positionInWorld viewBox)
('halos and balloon help' deleteBalloon deleteBalloonTarget: wantsHaloHandleWithSelector:inHalo:)
('hands' activeHand ifHandToBeDrawnForDamage:do:)
('initialization' initSortBlocks initialize stepListSortBlock)
('interaction loop' mainLoop millisecondsSinceLastCycle runProcess:)
('menu & halo' addWorldHaloMenuItemsTo:hand:)
('misc' fillRects: restoreDisplay)
('object serialization' objectForDataStream:)
('printing' printOn:)
('stepping' cleanseStepList runDeferredUIMessages runLocalStepMethods: startStepping:at:selector:stepTime: stopStepping:selector: stopSteppingMorph:)
('structure' topmostWorld world)
('submorphs-accessing' allMorphsDo:)
('submorphs-add/remove' addMorph:centeredNear: center:near: removeMorph:)
('submorphs-menus' menuNshortcutsSpecsDo: smalltalk theme worldMenuSpec)
('taskbar' hideTaskbar showTaskbar taskbar taskbarDeleted)
('testing' isReallyUnlocked isReallyVisible)
('ui services' request:initialAnswer:orCancel: request:initialAnswer:verifying: request:initialAnswer:verifying:do:orCancel: request:initialAnswer:verifying:orCancel:)
('update cycle' checkForNewScreenSize checkIfUpdateNeeded doOneCycleNow doOneCycleNowOn: doOneCycleOn:delay: doOneMinimalCycleNow whenUIinSafeState:)
('windows' bringWindowsFullOnscreen cleanUpWorldExceptFor: closeUnchangedWindows collapseAll findATranscript findAWindowSatisfying:orMakeOneUsing:)
('world menu' collapseNonWindows deleteNonWindows findAChangeSorter: findAFileList: findAMessageNamesWindow: findATranscript: findDirtyBrowsers: findDirtyWindows: findWindow: getMenu restoreAll)
('world state' allNonWindowRelatedSubmorphs deleteAllHalos fullRepaintNeeded haloMorphsDo:)
!


!ChangeSelectorKeepingParameters class reorganize!
('instance creation' from:to:implementors:senders: from:to:in: from:to:inCategoriesAndHierarchyOf:organizedBy: from:to:inCategoryOf:organizedBy: from:to:inHierarchyOf: from:to:inSystem:)
('pre-conditions' assert:hasTheSameNumberOfArgumentsAs: assert:isNotEqualTo: assert:isOfSameTypeAs: assertIsValidToRenameFrom:to: assertNoImplementorClassIn:implements: isRenamingBetweenBinary:andKeywordOfOneParameter: warnIfImplementionsOf:overridesImplementationInSuperclassesOf:)
('exceptions' errorMessageForNewSelector:doesNotHaveSameNumberOfArgumentsAs: errorMessageForNewSelector:implementedInAll: errorMessageForNewSelector:isNotOfSameTypeAs: newSelectorCanNotBeEmptyErrorMessage newSelectorEqualToOldSelectorErrorMessage oldSelectorCanNotBeEmptyErrorMessage signalNewSelector:doesNotHaveSameNumberOfArgumentsAs: signalNewSelector:implementedInAll: signalNewSelector:isNotOfSameTypeAs: signalNewSelectorEqualToOldSelector)
('warnings' warnImplementionOf:in:willOverrideImplementationIn: warningMessageForImplementationOf:in:willOverrideImplementationIn:)
('conversion' collectCompiledMethodsOf:)
!


!PushUpMethod class reorganize!
('instance creation' for: for:additionallyRemovingFrom:pushingUp:)
('pre-conditions' assert:areSiblingsOf: assert:isEquivalentlyImplementedIn: assert:isImplementedIn: assert:isValidToRemoveFrom: assertIsValidToPushUp: assertIsValidToRemove:)
('warnings' accessingInstanceVariableWarningMessage: methodWithDifferentImplementationInSuperclass: warnIfDifferentImplementationInSuperclass: warnIfReferencesInstanceVariables:)
('exceptions' errorMessageForMethodCannotBeRemovedMethodFrom: errorMessageForNoSiblings: errorMessageForNotEquivalentMethods: signalMethodCannotBeRemovedMethodFrom: signalNoSiblings: signalNotEquivalentMethodsFor:)
('instance variables' selectAccessedInstanceVariables: selectAccessedInstanceVariablesThatCanBePushedUpFrom: selectInstanceVariablesToPushUpFrom:)
('implemented superclass' checkIfMethodIsImplementedInSuperclass:)
('equivalent methods' equivalentMethodsOfSiblingsOfAll: is:equivalentIn:)
('dependent methods' dependantMethodsOf: selectAllMessageSendsToSelfNotImplementedInSuperClassFrom: selectDependantSelectorsFrom:using: selectorsSentToSelf:)
!

