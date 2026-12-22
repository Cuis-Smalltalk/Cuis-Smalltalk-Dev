'From Cuis7.11 [latest update: #8452] on 22 December 2026 at 3:42:18 pm'!

!FeatureProvidesRecord methodsFor: 'fileIn/fileOut' stamp: 'jmv 22/Dec/2026, 5:19:14 pm (UTC)'!
fileIn
	"Nothing to do"! !

!FeatureProvidesRecord methodsFor: 'fileIn/fileOut' stamp: 'jmv 22/Dec/2026, 5:19:17 pm (UTC)'!
fileOutOn: aFileStream
	"Nothing to do"! !


!FeatureRequiresRecord methodsFor: 'fileIn/fileOut' stamp: 'jmv 22/Dec/2026, 5:19:20 pm (UTC)'!
fileIn
	"Nothing to do"! !

!FeatureRequiresRecord methodsFor: 'fileIn/fileOut' stamp: 'jmv 22/Dec/2026, 5:19:23 pm (UTC)'!
fileOutOn: aFileStream
	"Nothing to do"! !


!ChangeListElement reorganize!
('accessing' changeClass changeClassName compilerClass methodSelector string)
('testing' isClassComment isClassDefinition isClassDeletion isClassRenamed isDoIt isMethod isMethodDefinition isMethodDeletion)
('perform' addToCodeFile:)
('fileIn/fileOut' fileIn fileOutOn:)
!


!ClassCommentChange reorganize!
('accessing' changeClass changeClassName dateAndTime stamp string)
('initialization' class:stamp:string:)
('testing' isClassComment)
('perform' addToCodeFile:)
('fileIn/fileOut' fileIn fileOutOn:)
!


!ClassDefinitionChange reorganize!
('accessing' changeClass changeClassName dateAndTime isMetaClassChange stamp string)
('initialization' class:category:meta:stamp:string:)
('testing' isClassDefinition)
('perform' addToCodeFile:)
('fileIn/fileOut' fileIn fileOutOn:)
!


!ClassDeletionChange reorganize!
('accessing' changeClass changeClassName stamp string)
('initialization' className: initialize initializeClassName:definition:appliesOnlyTo:stamp:)
('testing' isClassDeletion)
('perform' addToCodeFile:)
('fileIn/fileOut' fileIn fileOutOn:)
('services' command)
!


!ClassRenamedChange reorganize!
('accessing' changeClass changeClassName newClassName stamp string)
('initialization' initializeFrom:to:stamp:)
('testing' isClassRenamed)
('perform' addToCodeFile:)
('fileIn/fileOut' fileIn fileOutOn:)
('services' command)
!


!FeatureProvidesRecord reorganize!
('accessing' feature string)
('initialization' feature:)
('perform' addToCodeFile:)
('fileIn/fileOut' fileIn fileOutOn:)
!


!FeatureRequiresRecord reorganize!
('accessing' feature string)
('initialization' feature:)
('perform' addToCodeFile:)
('fileIn/fileOut' fileIn fileOutOn:)
!


!MethodDefinitionChange reorganize!
('accessing' category changeClass changeClassName dateAndTime isMetaClassChange methodSelector properties stamp string)
('initialization' class:category:meta:stamp:properties:selector:string:)
('testing' isMethod isMethodDefinition)
('perform' addToCodeFile:)
('fileIn/fileOut' fileIn fileOutOn:)
!


!MethodDeletionChange reorganize!
('accessing' changeClass changeClassName isMetaClassChange methodSelector stamp string)
('initialization' initialize initializeMethodReference:appliesOnlyTo:source:stamp: methodReference:)
('testing' isMethod isMethodDeletion)
('perform' addToCodeFile:)
('fileIn/fileOut' fileIn fileOutOn:)
('services' command)
!


!PreambleRecord reorganize!
('accessing' dateAndTime stamp string)
('initialization' string:)
('perform' addToCodeFile:)
('fileIn/fileOut' fileIn fileOutOn:)
!


!UnspecificRecord reorganize!
('accessing' dateAndTime stamp string)
('initialization' string:)
('testing' isDoIt)
('perform' addToCodeFile:)
('fileIn/fileOut' fileIn fileOutOn:)
!

