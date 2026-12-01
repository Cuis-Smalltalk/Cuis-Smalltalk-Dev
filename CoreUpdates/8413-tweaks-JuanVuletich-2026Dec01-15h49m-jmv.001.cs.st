'From Cuis7.9 [latest update: #8412] on 1 December 2026 at 5:04:05 pm'!

!UniFileStream methodsFor: 'open/close' stamp: 'jmv 1/Dec/2026, 6:01:47 pm (UTC)'!
open: pathName forWrite: writeMode
	"Open the file with the given path/name. If writeMode is true, allow writing, otherwise open the file in read-only mode."
	"Changed to do a GC and retry before failing ar 3/21/98 17:25"
	fileID := UniFileStream retryWithGC: [ self primOpen: pathName asUtf8Bytes writable: writeMode ]
					until: [ :id | id notNil ]
					forFileNamed: pathName.
	fileID ifNil: [^ nil].  "allows sender to detect failure"
	name := pathName.
	"jmv: Register after setting name. Name is assumed to be defined for registered objects."
	self register.
	rwmode := writeMode.
	buffer1 := ByteArray new: 1.
	self useCodePoints.
	self enableReadBuffering.! !

!UniFileStream methodsFor: 'primitives' stamp: 'jmv 1/Dec/2026, 6:02:43 pm (UTC)'!
primOpen: pathNameAsUtf8Bytes writable: writableFlag
	"Open a file of the given name, and return the file ID obtained.
	If writableFlag is true, then
		if there is none with this name, then create one
		else prepare to overwrite the existing from the beginning
	otherwise
		if the file exists, open it read-only
		else return nil"

	<primitive: 'primitiveFileOpen' module: 'FilePlugin'>
	^ nil
! !

