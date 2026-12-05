'From Cuis7.9 [latest update: #8427] on 5 December 2026 at 5:35:44 pm'!

!Cursor class methodsFor: 'instance creation' stamp: 'jmv 5/Dec/2026, 8:32:19 pm (UTC)'!
normalCursorBig
	"Answer the default top left pointing arrow cursor.
	This is an anti aliased big version drawn with Vector Graphics"

	| cursor |
	cursor := CursorWithAlpha extent: 32@32 depth: 32.
	(VectorEngineWholePixel onForm: cursor subPixelAntiAliasing: false)
		enableTargetTranslucency;
		geometryTransformation: (AffineTransformation withScale: 1.8 position: 1@1);
		strokeWidth: 1.0 color: Color white fillColor: Color black do: [ :engine |
			engine
				pathSequence: #[
					0.0 0.0 0.0
					1.0 10.0 10.0
					1.0 5.56 10.0
					1.0 7.67 15.0
					1.0 6.67 16.0
					1.0 5.27 16.0
					1.0 3.16 11.0
					1.0 0.0 14.0
					1.0 0.0 0.0
					]
				].
	cursor offset: -3@ -3.
	cursor preMultiplyAlpha.
	^cursor! !

