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
TnParserTest >> assertDewBodySurvivesRoundTrip: bodyString [
	"Build a Dew module file, write it, parse the result, and check that nothing changed."

	| written parsed |
	written := String streamContents: [ :stream |
		           (TnDewModuleFile forModuleNamed: 'Example' body: bodyString)
			           writeOn: stream ].
	parsed := self parseString: written.
	self assert: parsed class identicalTo: TnDewModuleFile.
	self assert: parsed fileInfo canonicalName equals: 'Example.dew'.
	self assert: parsed body equals: bodyString.
	self
		assert: (String streamContents: [ :stream | parsed writeOn: stream ])
		equals: written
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
TnParserTest >> parseString: aString [
	"Answer the TnFile described by aString, as if it had been read from a file."

	^ TnFileParser new
		  parse: aString
		  fromFile: 'None' asFileReference
		  atOffset: 1
]

{ #category : 'support' }
TnParserTest >> stackClassFile [

	^ self _testFileDirectory / 'Stack.class.st'
]

{ #category : 'tests' }
TnParserTest >> testMalformedClassFileIsSyntaxError [
	"Freeform text is only allowed after a header whose contentType is dewModule."

	| source |
	source := String streamContents: [ :stream |
		          (TnFileInfo new
			           contentType: 'classFile';
			           canonicalName: 'Broken.class.st';
			           yourself) writeOn: stream.
		          stream
			          lf;
			          << 'This is not a class definition';
			          lf ].
	self should: [ self parseString: source ] raise: PikaSyntaxError
]

{ #category : 'tests' }
TnParserTest >> testParseDewModule [
	"The fixture's body contains unbalanced delimiters, backslashes, and text that looks like Tonel."

	| inputFile inputString headerEnd bodyStart parseResult |
	inputFile := self _testFileDirectory / 'Freeform.dew'.
	inputString := inputFile contents.
	headerEnd := '}' , String lf , String lf.
	bodyStart := (inputString findString: headerEnd) + headerEnd size.
	parseResult := TnFileParser new parseFile: inputFile.
	self assert: parseResult class identicalTo: TnDewModuleFile.
	self assert: parseResult fileInfo contentType equals: 'dewModule'.
	self assert: parseResult fileInfo canonicalName equals: 'Freeform.dew'.
	self
		assert: parseResult body
		equals: (inputString copyFrom: bodyStart to: inputString size).
	self
		assert: (String streamContents: [ :stream | parseResult writeOn: stream ])
		equals: inputString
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

{ #category : 'tests' }
TnParserTest >> testWriteAndParseEmptyDewModule [

	self assertDewBodySurvivesRoundTrip: ''
]

{ #category : 'tests' }
TnParserTest >> testWriteAndParseNewDewModule [

	self
		assertDewBodySurvivesRoundTrip:
			'defineConstant: Example' , String lf , 'value: 16 :i8' , String lf;
		assertDewBodySurvivesRoundTrip: 'no newline at end';
		assertDewBodySurvivesRoundTrip: String lf , String lf , 'leading blank lines'
]
