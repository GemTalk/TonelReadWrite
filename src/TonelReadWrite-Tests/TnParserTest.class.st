"
Tests that valid test files can be parsed to a model and re-written from that model without change.
Let's also see how Pharo Tonel handles ""double quotes.""
"
Class {
	#name : 'TnParserTest',
	#superclass : 'TestCase',
	#category : 'TonelReadWrite-Tests',
	#package : 'TonelReadWrite-Tests'
}

{ #category : 'support' }
TnParserTest >> _testFileDirectory [
	"Answer the directory where our test Tonel files reside."

	| repo |
	repo := IceRepository registry
		        detect: [ :each | each name = 'TonelReadWrite' ]
		        ifNone: [ self fail: 'TonelReadWrite repository not found' ].
	^ repo location / 'TestFiles'
]

{ #category : 'support' }
TnParserTest >> assertFileNamed: fileName roundTripsWithInstVars: expectedNames [
	"Parse the named test file, check its instance variable names and their order,
	and check that writing the result reproduces the file exactly."

	| inputFile inputString parseResult outStream |
	inputFile := self _testFileDirectory / fileName.
	inputString := inputFile contents.
	parseResult := TnFileParser new parseFile: inputFile.
	self assert: parseResult class identicalTo: TnClassDefinitionFile.
	self
		assert: (parseResult classDefinition optionalProperties at: 'instVars')
		equals: expectedNames.
	outStream := WriteStream on: (String new: inputString size).
	parseResult writeOn: outStream.
	self assert: outStream contents equals: inputString
]

{ #category : 'support' }
TnParserTest >> stackClassFile [

	^ self _testFileDirectory / 'Stack.class.st'
]

{ #category : 'tests' }
TnParserTest >> testParseMultipleInstVars [
	"The names are not in alphabetical order, since declaration order must be preserved."

	self
		assertFileNamed: 'MultipleInstVars.class.st'
		roundTripsWithInstVars: #( 'zebra' '%entryPoint' 'apple' )
]

{ #category : 'tests' }
TnParserTest >> testParseOneInstVar [

	self
		assertFileNamed: 'OneInstVar.class.st'
		roundTripsWithInstVars: #( 'first' )
]

{ #category : 'tests' }
TnParserTest >> testParseStack [

	| inputFile inputString parseResult outStream |
	inputFile := self stackClassFile.
	inputString := inputFile contents.
	parseResult := TnFileParser new parseFile: inputFile.
	self assert: parseResult class identicalTo: TnClassDefinitionFile.
	outStream := WriteStream on: (String new: inputString size).
	parseResult writeOn: outStream.
	self assert: outStream contents equals: inputString
]
