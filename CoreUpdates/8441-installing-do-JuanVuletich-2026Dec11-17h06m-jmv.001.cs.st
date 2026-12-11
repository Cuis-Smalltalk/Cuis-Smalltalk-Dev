'From Cuis7.9 [latest update: #8440] on 11 December 2026 at 5:06:52 pm'!

!ChangeSet class methodsFor: 'change set to use' stamp: 'jmv 11/Dec/2026, 7:57:48 pm (UTC)'!
installing: descriptiveString do: aBlock

	Installing := 'Install-', descriptiveString.
	aBlock ensure: [ Installing := nil ].! !

