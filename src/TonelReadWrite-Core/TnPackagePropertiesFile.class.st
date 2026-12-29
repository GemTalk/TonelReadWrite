"
I model a package.st file, which holds the name, other properties and optional comment of the package in its directory.
"
Class {
	#name : 'TnPackagePropertiesFile',
	#superclass : 'TnFile',
	#instVars : [
		'packageComment',
		'packageInfo'
	],
	#category : 'TonelReadWrite-Core-Model',
	#package : 'TonelReadWrite-Core',
	#tag : 'Model'
}

{ #category : 'accessing' }
TnPackagePropertiesFile >> fileInfo: aFileInfo [

	aFileInfo contentType = 'packageProperties' ifFalse: [
		self error:
			'A package properties file should have a contentType of "packageProperties" but found "'
			, aFileInfo contentType , '"' ].
	aFileInfo canonicalName = 'package.st' ifFalse: [
		self error:
			'A package properties file''s canonical name should be "package.st" but is: '
			, aFileInfo canonicalName ].
	super fileInfo: aFileInfo
]

{ #category : 'accessing' }
TnPackagePropertiesFile >> packageComment [
	"Nil if the file has no package comment."

	^ packageComment
]

{ #category : 'accessing' }
TnPackagePropertiesFile >> packageComment: aStringOrNil [

	packageComment := aStringOrNil
]

{ #category : 'accessing' }
TnPackagePropertiesFile >> packageInfo [
	"A Dictionary of all the package's properties, including its name."

	^ packageInfo
]

{ #category : 'accessing' }
TnPackagePropertiesFile >> packageInfo: aDictionary [

	(aDictionary includesKey: 'name') ifFalse: [
		self error: 'A package must have a "name" property' ].
	packageInfo := aDictionary
]

{ #category : 'accessing' }
TnPackagePropertiesFile >> packageName [

	^ packageInfo at: 'name'
]

{ #category : 'writing' }
TnPackagePropertiesFile >> writeOn: aStream [

	| optionalProperties |
	super writeOn: aStream.
	aStream lf.
	packageComment ifNotNil: [
		self writeComment: packageComment on: aStream ].
	optionalProperties := packageInfo copy.
	optionalProperties removeKey: 'name'.
	self
		writeMapNamed: 'Package'
		withRequiredProperties: { ('name' -> self packageName) }
		optionalProperties: optionalProperties
		on: aStream
]
