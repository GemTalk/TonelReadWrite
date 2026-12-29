"
I model a Tonel file, named <ClassName>.extension.st, that contains one TnClassExtension.
"
Class {
	#name : 'TnClassExtensionFile',
	#superclass : 'TnFile',
	#instVars : [
		'classExtension'
	],
	#category : 'TonelReadWrite-Core-Model',
	#package : 'TonelReadWrite-Core',
	#tag : 'Model'
}

{ #category : 'accessing' }
TnClassExtensionFile >> classExtension [

	^ classExtension
]

{ #category : 'accessing' }
TnClassExtensionFile >> classExtension: aClassExtension [

	classExtension := aClassExtension
]

{ #category : 'accessing' }
TnClassExtensionFile >> fileInfo: aFileInfo [

	aFileInfo contentType = 'classExtensionFile' ifFalse: [
		self error:
			'A class extension file should have a contentType of "classExtensionFile" but found "'
			, aFileInfo contentType , '"' ].
	(aFileInfo canonicalName endsWith: '.extension.st') ifFalse: [
		self error:
			'A class extension file''s canonical name should end in ".extension.st" but is: '
			, aFileInfo canonicalName ].
	super fileInfo: aFileInfo
]

{ #category : 'writing' }
TnClassExtensionFile >> writeOn: aStream [

	super writeOn: aStream.
	aStream lf.
	classExtension writeOn: aStream
]
