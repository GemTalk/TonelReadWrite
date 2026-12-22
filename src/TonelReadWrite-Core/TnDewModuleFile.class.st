"
I represent a Dew module file: a Tonel file header with a contentType of ""dewModule"", a blank line, then the Dew source code.

My body is that source code, a string which is read and written verbatim. The Tonel parser does not interpret it.
"
Class {
	#name : 'TnDewModuleFile',
	#superclass : 'TnFile',
	#instVars : [
		'body'
	],
	#category : 'TonelReadWrite-Core-Model',
	#package : 'TonelReadWrite-Core',
	#tag : 'Model'
}

{ #category : 'instance creation' }
TnDewModuleFile class >> forModuleNamed: nameString body: bodyString [
	"nameString is the module name without the .dew extension.
	bodyString is the Dew source code, which will be written verbatim."

	^ self new initializeForModuleNamed: nameString body: bodyString
]

{ #category : 'accessing' }
TnDewModuleFile >> body [

	^ body
]

{ #category : 'accessing' }
TnDewModuleFile >> body: aString [

	body := aString
]

{ #category : 'accessing' }
TnDewModuleFile >> fileInfo: aFileInfo [

	aFileInfo contentType = 'dewModule' ifFalse: [
		self error:
			'A Dew module file should have a contentType of "dewModule" but found "'
			, aFileInfo contentType , '"' ].
	(aFileInfo canonicalName endsWith: '.dew') ifFalse: [
		self error:
			'A Dew module file''s canonical name should end in ".dew" but is: '
			, aFileInfo canonicalName ].
	super fileInfo: aFileInfo
]

{ #category : 'initialization' }
TnDewModuleFile >> initializeForModuleNamed: moduleName body: bodyString [

	self fileInfo: (TnFileInfo new
			 contentType: 'dewModule';
			 canonicalName: moduleName , '.dew';
			 yourself).
	body := bodyString
]

{ #category : 'writing' }
TnDewModuleFile >> writeOn: aStream [
	"Write the file header, a blank line, then my body verbatim."

	super writeOn: aStream.
	aStream
		lf;
		<< body
]
