'From Cuis7.9 [latest update: #8432] on 10 December 2026 at 4:00:24 pm'!

!CodeWindow methodsFor: 'menu commands' stamp: 'jmv 10/Dec/2026, 7:00:10 pm (UTC)'!
browseVersions
	"Create and schedule a Versions Browser, showing all versions of the 
	currently selected message. Answer the browser or nil."
	| method class |
	model selectedMessageName isNil ifTrue: [
		^self.
		"^ VersionsBrowserWindow
			browseCommentOf: model selectedClass" ].
	method := model currentCompiledMethod.
	"because maybe the method has been removed --- unhelpful"
	method isNil ifTrue: [^self].
	class := method methodClass.
	"Use the current version if it was updated elsewhere."
	method := class compiledMethodAt: method selector.
	^ MethodVersionsBrowserWindow 
		browseVersionsOf: method
		class: class theNonMetaClass 
		meta: class isMeta
		category: (class organization categoryOfElement: method selector)
		selector: method selector! !

