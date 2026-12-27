Class {
	#name : 'TnSquareBracketsParser',
	#superclass : 'TnParser',
	#category : 'TonelReadWrite-Core-Parser',
	#package : 'TonelReadWrite-Core',
	#tag : 'Parser'
}

{ #category : 'support' }
TnSquareBracketsParser class >> grammarSource [
	"self initializeGrammar"

	^ '
	start <- code:(MethodSource !.);
	MethodSource <- Whitespace? messagePattern:(MessagePattern) methodBody:SmalltalkCode;
	' , self methodGrammarSource
]

{ #category : 'private - astNodeLabels' }
TnSquareBracketsParser >> code: astNode [
	"Answer the method AST"

	^ astNode
]
