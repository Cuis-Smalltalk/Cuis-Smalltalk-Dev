'From Cuis7.9 [latest update: #8401] on 27 November 2026 at 4:51:53 pm'!

!InnerTextMorph methodsFor: 'notifications' stamp: 'jmv 27/Nov/2026, 7:50:18 pm (UTC)'!
possiblyChanged
	| embeddedMorphs w |
	model textSize = 0 ifFalse: [
		w := self world.
		embeddedMorphs := model actualContents embeddedMorphs.
		self submorphsDo: [:each| 
			(embeddedMorphs includes: each) ifFalse: [
				self privateRemove: each.
				each privateOwner: nil.
				each outOfWorld: w ]].
		embeddedMorphs do: [ :each|
			each owner == self ifFalse: [
				self addMorphFront: each.
				each hide "Show it only when properly located"]]].
	(owner is: #ScrollPane) ifTrue: [
		owner possiblyChanged ].
	self redrawNeeded.! !

