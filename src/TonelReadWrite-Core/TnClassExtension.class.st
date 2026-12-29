"
I model the extension of a class by a package other than the one that defines the class. My name is the name of the extended class.
"
Class {
	#name : 'TnClassExtension',
	#superclass : 'TnNode',
	#instVars : [
		'name',
		'instanceMethods',
		'classMethods'
	],
	#category : 'TonelReadWrite-Core-Model',
	#package : 'TonelReadWrite-Core',
	#tag : 'Model'
}

{ #category : 'accessing' }
TnClassExtension >> addMethod: methodDefinition [

	| dict |
	methodDefinition definingClass = name ifFalse: [
		self error: 'Method should extend class "' , name
			, '," but says it is defined in: ' , methodDefinition definingClass ].
	dict := methodDefinition isMeta
		        ifTrue: [ classMethods ]
		        ifFalse: [ instanceMethods ].
	dict
		at: methodDefinition selector
		ifPresent: [
			self error: 'Duplicate method selector in class extension: #'
				, methodDefinition selector ]
		ifAbsentPut: [ methodDefinition ]
]

{ #category : 'accessing' }
TnClassExtension >> classMethods [

	^ classMethods
]

{ #category : 'initializing' }
TnClassExtension >> initialize [

	super initialize.
	classMethods := Dictionary new.
	instanceMethods := Dictionary new
]

{ #category : 'accessing' }
TnClassExtension >> instanceMethods [

	^ instanceMethods
]

{ #category : 'accessing' }
TnClassExtension >> name [
	"The name of the class that I extend."

	^ name
]

{ #category : 'accessing' }
TnClassExtension >> name: aString [

	name := aString
]

{ #category : 'writing' }
TnClassExtension >> writeOn: aStream [
	"Write my contents on aStream, in Tonel format."

	self
		writeMapNamed: 'Extension'
		withRequiredProperties: { ('name' -> name) }
		optionalProperties: Dictionary new
		on: aStream.
	self
		sortAndWriteDictionary: classMethods on: aStream;
		sortAndWriteDictionary: instanceMethods on: aStream
]
