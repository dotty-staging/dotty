---
layout: doc-page
title: "Scala 3 Syntax Summary"
---

The following description of Scala tokens uses literal characters `‘c’` when
referring to the ASCII fragment `\u0000` – `\u007F`.

Informal descriptions are typeset as `“some comment”`.

## Lexical Syntax

The lexical syntax of Scala is given by the following grammar in EBNF form:

```ebnf
whiteSpace       ::=  ‘\u0020’ | ‘\u0009’ | ‘\u000D’ | ‘\u000A’
upper            ::=  ‘A’ | ... | ‘Z’ and any character in Unicode categories Lu, Lt or Nl,
                      and any character in Unicode categories Lo and Lm that doesn't have
                      contributory property Other_Lowercase
lower            ::=  ‘a’ | ... | ‘z’ | ‘_’ and any character in Unicode category Ll,
                      and any character in Unicode categories Lo or Lm that has contributory
                      property Other_Lowercase
letter           ::=  upper | lower
digit            ::=  ‘0’ | ... | ‘9’
binaryDigit      ::=  '0' | '1'
paren            ::=  ‘(’ | ‘)’ | ‘[’ | ‘]’ | ‘{’ | ‘}’
delim            ::=  ‘`’ | ‘'’ | ‘"’ | ‘.’ | ‘;’ | ‘,’
opchar           ::=  ‘!’ | ‘#’ | ‘%’ | ‘&’ | ‘*’ | ‘+’ | ‘-’ | ‘/’ | ‘:’ |
                      ‘<’ | ‘=’ | ‘>’ | ‘?’ | ‘@’ | ‘\’ | ‘^’ | ‘|’ | ‘~’
                      and any character in Unicode categories Sm or So
printableChar    ::=  all characters in [\u0020, \u007E] inclusive
UnicodeEscape    ::=  ‘\’ ‘u’ hexDigit hexDigit hexDigit hexDigit
                   |  `\` 'U' hexDigit hexDigit hexDigit hexDigit hexDigit hexDigit hexDigit hexDigit
hexDigit         ::=  ‘0’ | ... | ‘9’ | ‘A’ | ... | ‘F’ | ‘a’ | ... | ‘f’
charEscapeSeq    ::=  ‘\’ (‘b’ | ‘t’ | ‘n’ | ‘f’ | ‘r’ | ‘"’ | ‘'’ | ‘\’)
escapeSeq        ::=  UnicodeEscape | charEscapeSeq

symid            ::=  opchar {opchar}
varid            ::=  lower idrest
alphaid          ::=  upper idrest
                   |  varid
idrest           ::=  {letter | digit} [‘_’ symid]
op               ::=  symid
                   |  ‘`’ { charNoBackQuoteOrNewline | escapeSeq } ‘`’
id               ::=  alphaid | op
assignop         ::=  symid '='                      # but not '==', '!=', '<=', '>='

integerLiteral   ::=  (decimalNumeral | hexNumeral | binaryNumeral)
decimalNumeral   ::=  digit [{digit | ‘_’} digit]
hexNumeral       ::=  ‘0’ (‘x’ | ‘X’) hexDigit [{hexDigit | ‘_’} hexDigit]
binaryNumeral    ::=  ‘0’ (‘b’ | ‘B’) binaryDigit [{binaryDigit | ‘_’} binaryDigit]

floatingPointLiteral
                 ::=  decimalNumeral (‘.’ decimalNumeral [exponentPart] | exponentPart)
                   |  '.' decimalNumeral [exponentPart]
exponentPart     ::=  (‘E’ | ‘e’) [‘+’ | ‘-’] digit [{digit | ‘_’} digit]

numericLiteral   ::=  (integerLiteral  |  floatingPointLiteral)

stringLiteral    ::=  ‘"’ {charNoDoubleQuoteOrNewline | escapeSeq} ‘"’
                   |  '\'' {charNoSingleQuoteOrNewline | escapeSeq} ‘\'’
                   |  ‘"""’ {charNoDoubleQuote | '\' '"'} ‘"""’
                   |  ‘\'\'\'’ {charNoSingleQuote | '\' '\''} ‘\'\'\'’

interpolatedString
                 ::=  alphaid ‘"’ {charNoDoubleQuoteOrNewline | escapeSeq} ‘"’
                   |  alphaid ‘"""’ {[‘"’] [‘"’] char\‘"’ | escape} {‘"’} ‘"""’
                   |  alphaid ‘'’ {charNoSingleQuoteOrNewline | escapeSeq} ‘'’
                   |  alphaid ‘'''’ {[‘'’] [‘'’] char\‘'’ | escape} {‘'’} ‘'''’

interpolatedStringPart
                 ::= printableChar \ (‘"’ | ‘$’ | ‘\’) | escape
escape           ::=  ‘{{'
                   |  ‘}}’
                   |  ‘{’ Block '}'


comment          ::=  ‘#’ “any sequence of characters up to end of line”
                   |  '#' '[' “any sequence of characters not including ']' '#'" ']' '#'

nl               ::=  “new line character”
semi             ::=  ‘;’ |  nl {nl}
```

## Indentation

The lexical analyzer inserts `indent` that represent regions of indented code
after `:`, `=`, `:=`, `=>`, or `?=>` at the end of a line, if the following line
is indented more than the current one. A matching `dedent` token is inserted
when the indentation is at most the indentation of the current line.

## Keywords

### Regular keywords

```
and  as  break  case  class  continue  def  derives  elif  else
enum  except  export  extends  extension  False  finally
for  from  if  in  is  import  match  new  not  None  object  or
private  raise  return  self  super  trait  True  try  type
uses  using  val  var  while  with
:  =  _  ->  =>  ?->  ?=>  <:  >:  :=  '@'
```

### Soft keywords

```
consume  end  erased  exclude  initially  inline  into  lazy  only
opaque  open  override  rd  sealed  transparent  update  witness
*  +  -  ==  !=  <  >  <=  >=  ?  ^
```

See the [separate section on soft keywords](../reference/soft-modifier.md) for additional
details on where a soft keyword is recognized.

## Context-free Syntax

The context-free syntax of Scala is given by the following EBNF
grammar:

### Literals and SimpleRefs
```ebnf
Literal        ::=  [‘-’] numericLiteral
                 |  stringLiteral
                 |  'True'
                 |  'False'
                 |  'None'

QualId            ::=  id {‘.’ id}

BoundName         ::=  id | '_'

ClassQualifier    ::=  ‘[’ id ‘]’
SimpleRef         ::=  [('self' | 'super') [ClassQualifier] '.'] id
Self              ::=  'self' [ClassQualifier]
PathRef           ::=  SimpleRef {'.' id}
Singleton         ::=  (SimpleRef | Self) {'.' id}
```

### Types

```ebnf
Type              ::=  Type1  |  INDENT Type1 DEDENT
Type1             ::=  FunType
                    |  MatchType
                    |  InfixType
FunType           ::=  ParamsOfFunType (Arrow | ContextArrow) Type
                    |  TypeParams '->' Type
MatchType         ::=  'match' InfixType ':' TypeCaseClauses
TypeCaseClauses   ::=  TypeCaseClause {[nl] TypeCaseClause}
                    |  INDENT TypeCaseClause {[nl] TypeCaseClause} DEDENT
TypeCaseClause    ::=  ‘case’ (InfixType | ‘_’) ':' Type
InfixType         ::=  CapType
                    |  InfixTypeArg op InfixTypeArg {op InfixTypeArg}
InfixTypeArg      ::=  CapType  |  ‘?’  |  '_'
CapType           ::=  AnnotType ['^' [CapSet]]
AnnotType         ::=  SimpleType {Annotation}
SimpleType        ::=  PathRef [TypeArgs]
                    |  '(' [{TypeOrBounds}_','] ‘)’
                    |  '(' {NameAndType}_‘,’ ‘)’
                    |  '(' '_' ':' Type ')'.id
                    |  RefinedType
                    |  SetType
                    |  SimpleType '?'
RefinedType       ::=  '{' BoundName ':' Type 'with' Refinements '}'
Refinements       ::=  {Dcl}_semi  |  ':' INDENT {Dcl}_semi DEDENT
SetType           ::=  '{' [{CapRef | Literal}_','] '}'
TypeArgs          ::=  ‘[’ TypeArg {‘,’ TypeArg} ‘]’s
TypeArg           ::=  [id '='] TypeOrBounds
TypeOrBounds      ::=  Type  |  (‘?’ | '_') TypeBounds
TypeBounds        ::=  [‘>:’ Type] [‘<:’ Type]
NameAndType       ::=  id ':' TypeOrBounds

CapSet            ::=  '{' [{CapRef}_','] '}'
CapRef            ::=  Singleton [OnlyFilter] {ExcludeFilter} ['.' 'rd']
                    |  'rd'
OnlyFilter        ::=  '.' 'only' '[' QualId ']'
ExcludeFilter     ::=  '.' 'exclude' '[' QualId ']'

Arrow             ::=  ‘=>’  |  ‘->’ [CapSet]
ContextArrow      ::=  ‘?=>’ |  ‘?->’ [CapSet]
```

### Expressions

```ebnf
SuiteExpr         ::=  Suite
                    |  Expr
Suite             ::=  ':' {Expr}_';'               # if all `;' are on one line
SuiteIfOuter      ::=  Suite                        # if ':' is not in follow set
Expr              ::=  INDENT block DEDENT
                    |  ParamPrefix Expr
                    |  [‘inline’] ‘if’ Conditional
                    |  ['inline'] MatchExpr
                    |  ‘while’ SuiteExpr Suite
                    |  ‘try’ Suite
                       ( Except {Except} [‘finally’ Suite]
                       | ‘finally’ Suite )
                    |  'raise' [SuiteExpr ['from' SuiteExpr]]
                    |  'return' [SuiteIfOuter | Expr]
                    |  ForPrefix Suite
                    |  'with' TestExpr ['as' id] Suite
                    |  ['witness'] 'object' Template
                    |  {Assignee}_',' ':=' Expr
                    |  TestExpr {assignop TestExpr}
ParamPrefix       ::=  FunParams (‘=>’ | ‘?=>’)
                    |  TypeParams ‘=>’
Conditional       ::=  SuiteExpr Suite [ElsePart]
ElsePart          ::=  ['else' Suite | ('elif' | 'else' 'if') Conditional]
Except            ::=  'except' [InfixType ['as' id]] Suite
MatchExpr         ::=  'match' SuiteExpr ':' CaseClauses
CaseClauses       ::=  CaseClause {[nl] CaseClause}
                    |  INDENT CaseClause {[nl] CaseClause} DEDENT
CaseClause        ::=  ‘case’ Pattern [Guard] (Suite | 'if' MatchExpr)
Guard             ::=  [nl] 'if' (OrExpr | Suite)
Assignee          ::=  [SimpleExpr '.'] id
                    |  SimpleExpr Arguments
TestExpr          ::=  OrExpr ['if' OrExpr 'else' TestExpr]
OrExpr            ::=  AndExpr {'or' (AndExpr | Suite)}
AndExpr           ::=  NotExpr {'and' (NotExpr | Suite)}
NotExpr           ::=  Comparison | 'not' (Comparison | Suite)
Comparison        ::=  InfixExpr {CompOp (InfixExpr | Suite)}
CompOp            ::=  '<' | '>' | '==' | '>=' | '<=' | '!=' | 'in' | 'not' 'in' | 'is' | 'is' 'not'
InfixExpr         ::=  PrefixExpr {op (PrefixExpr | Suite)}
PrefixExpr        ::=  [PrefixOperator] SimpleExpr
PrefixOperator    ::=  ‘-’ | ‘+’ | ‘~’
SimpleExpr        ::=  SimpleRef
                    |  Self
                    |  Literal
                    |  interpolatedString
                    |  ‘_’
                    |  ‘new’ [ConstrApp] [TemplateBody]
                    |  ‘(’ [ExprsInParens] ‘)’
                    |  ‘(’ [NamedExprsInParens] ‘)’
                    |  '[' [ListExpr] ']'
                    |  '{' [ListExpr] '}'
                    |  '{' [DictExpr] '}'
                    |  SimpleExpr ‘.’ id
                    |  SimpleExpr '?'
                    |  SimpleExpr TypeArgs
                    |  SimpleExpr SuiteIfOuter
                    |  SimpleExpr Arguments

ExprsInParens     ::=  ExprInParens {‘,’ ExprInParens}
ExprInParens      ::=  Expr [‘:’ (Type1  |  Annotation)]
NamedExprsInParens ::= NamedExprInParens {‘,’ NamedExprInParens}
NamedExprInParens ::=  id '=' ExprInParens
Arguments         ::=  ‘(’ ([{Argument}_','] | ‘using’ {Argument}_',') ‘)’
Argument          ::=  [id '=']('*' SimpleExpr | ExprInParens [Generator])
ConstrApp         ::=  SimpleType {Arguments} {Annotation}
ListExpr          ::=  Expr ({',' Expr}  |  Generator)
DictExpr          ::=  DictItem ({',' DictItem}  |  Generator)
DictItem          ::=  Expr ':' Expr
Generator         ::=  ForPrefix [GeneratorRest]
ForPrefix         ::=  'for' ['case'] SinglePattern 'in' (OrExpr | Suite)
                    |  'for' SinglePattern '=' OrExpr
GeneratorRest     ::=  Generator
                    |  'if' OrExpr [GeneratorRest]
```

### Patterns

```ebnf
Pattern           ::=  SinglePattern { ‘|’ SinglePattern }
SinglePattern     ::=  InfixPattern ['as' id]
InfixPattern      ::=  SimplePattern { op SimplePattern }
SimplePattern     ::=  PatVar
                    |  Literal
                    |  Self
                    |  interpolatedString(Pattern)
                    |  '(' [Patterns | NamedPatterns] ')'
                    |  '[' SplicePatterns ']'
                    |  PathRef [TypeArgs] [PatternArguments]
PatVar            ::=  varid  |  ‘_’
PatternInParens   ::=  Pattern
                    |  ['witness'] PatVar ‘:’ Type
                    |  [‘-’] numericLiteral ‘:’ Type
Patterns          ::=  {PatternInParens}_','
PatternArguments  ::=  '(' [SplicePatterns | NamedPatterns] ')'
SplicePatterns    ::=  Patterns
                    |  [Patterns ‘,’] '*' PatVar [‘,’ Patterns]
NamedPatterns     ::=  {NamedPattern}_','
NamedPattern      ::=  id '=' PatternInParens
```

### Modifiers and Annotations

```ebnf
Modifier          ::=  AccessModifier
                    |  LocalModifier
                    |  ‘opaque’
                    |  ‘override’
AccessModifier    ::=  'private' [ClassQualifier]
LocalModifier     ::=  ‘sealed’
                    |  ‘open’
                    |  ‘witness’
                    |  ‘inline’
                    |  ‘transparent’
                    |  'lazy'
                    |  'into'
                    |  ‘erased’
                    |  ‘update’
                    |  ‘consume’
DefParamModifier  ::=  'inline'
                    |  'erased'
                    |  'consume'
ClsParamModifier  ::=  AccessModifier
                    |  ‘override’
                    |  DefParamModifier

Annotation        ::=  ‘@’ PathRef [TypeArgs] {Arguments}
```

### Type and Value Parameters

```ebnf
TypeParams        ::=  ‘[’ TypeParam {‘,’ TypeParam} ‘]’
TypeParam         ::=  {Annotation} [‘+’ | ‘-’] id ['^'] TypeAndCtxBounds ['=' Type]

ParamsOfFunType   ::=  InfixType
                    |  ‘(’ [ ContextTypes | {FunParam}_',' ] ‘)’
FunParam          ::=  ['erased'] Param
DefParamClause    ::=  TypeParams
                    |  DefParams
DefParams         ::=  '(' {DefParam}_',' ')'  |  UsingParams
UsingParams       ::=  '(' 'using' (ContextTypes | {DefParam}_',') ')'
ClsParams         ::=  '(' {ClsParam}_',' ')'
                    |  '(' 'using' (ContextTypes | {ClsParam}_',') ')'
ConstrParams      ::=  DefParams  |  UsingParams

DefParam          ::=  {Annotation [nl]} {DefParamModifier [nl]} Param
ClsParam          ::=  {Annotation [nl]} {ClsParamModifier [nl]} ['val' | 'var'] Param
Param             ::=  id ':' ParamTypeSpread ['=' Expr]
ParamType         ::=  [Arrow] Type
ParamTypeSpread   ::=  [Arrow] (['*'] Type)
ContextTypes      ::=  {ParamType}_','

FunParams         ::=  ‘(’ {Binding}_‘,’ ‘)’
                    |  BoundName
Binding           ::=  '_' [‘:’ Type]
                    |  ['erased'] id [‘:’ ParamType]

TypeAndCtxBounds  ::=  TypeBounds [‘:’ ContextBounds]
ContextBounds     ::=  ContextBound
                    |  '(' {ContextBound}_',' ')'
ContextBound      ::=  Type ['as' id]
```

### Definitions

```ebnf

Dcl               ::=  ‘val’ ValDcl
                    |  ‘var’ ValDcl
                    |  ‘def’ DefDcl
                    |  ‘type’ TypeDef
ValDcl            ::=  id ‘:’ Type
DefDcl            ::=  id {DefParamClause} ‘:’ Type

Def               ::=  'val' ValDef
                    |  ‘var’ VarDef
                    |  ‘def’ DefDef
                    |  ‘type’ TypeDef
                    |  ['case'] ‘class’ ClassDef
                    |  ['case'] ‘object’ ObjectDef
                    |  ‘trait’ ClassDef
                    |  ‘enum’ EnumDef
ValDef            ::=  BoundName [‘:’ Type] ‘=’ Expr
                    |  SinglePattern ‘=’ Expr
VarDef            ::=  BoundName [‘:’ Type] ‘:=’ Expr
                    |  SinglePattern ‘:=’ Expr
DefDef            ::=  id {[nl] DefParamClause} DefDefResult
DefDefResult      ::=  [‘:’ Type] ‘=’ Expr
                    |  ':' INDENT Block DEDENT
TypeDef           ::=  id [TypeParams | '^'] TypeAndCtxBounds [‘=’ Type]
ClassDef          ::=  id ClassConstr [Template]
ObjectDef         ::=  id [Template]
EnumDef           ::=  id ClassConstr InheritClauses EnumBody

SimpleValDef      ::=  BoundName '=' Expr

ClassConstr       ::=  [TypeParams] {[nl] ClsParams}

Template          ::=  InheritClauses [TemplateBody]
InheritClauses    ::=  [‘extends’ {ConstrApp}_',']
                       [‘derives’ {QualId}_‘,’]
                       [‘uses’ {UseRef}_‘,’]
UseRef            ::=  CapRef [‘initially’]
```

### Statements

```ebnf
CommonStat        ::=  Import
                    |  Extension
                    |  EndMarker
                    |  TrailingDocstring
                    |  SimpleValDef
                    |  Expr
BlockStat         ::=  CommonStat
                    |  {Annotation [nl]} {LocalModifier [nl]}  Def
                    |  'if' Check
                    |  'break'
                    |  'continue'
TemplateStat      ::=  CommonStat
                    |  {Annotation [nl]} {Modifier[nl]} (Def | Dcl)
                    |  Export
                    |  'val' SelfDef
SelfDef           ::=  'self' ':' Type

Import            ::=  ‘from’ ImportSource 'import' ImportSelectors
                    |  'import' ImportSource Renaming
Export            ::=  ‘from’ ImportSource 'export' ImportSelectors
                    |  'export' ImportSource Renaming
ImportSource      ::=  Singleton
                    |  '.' QualId
ImportSelectors   ::=  {id Renaming ','} (id Renaming | '*')
Renaming          ::=  ['as' BoundName]

Check             ::=  SuiteExpr ElsePart
Extension         ::=  ‘extension’ [TypeParams] {UsingParams}
                       ‘(’ DefParam ‘)’ {UsingParams} ExtMethods
ExtMethods        ::=  ExtMethod | ':' INDENT {ExtMethod}_semi DEDENT
ExtMethod         ::=  {Annotation [nl]} {Modifier [nl]} ‘def’ (DefDef | DefDcl)
                       [nl EndMarker | semi TrailingDocString]
                    |  Export
EndMarker         ::=  ‘end’ id             # on its own line
TrailingDocstring ::=  stringLiteral

EnumStat          ::=  TemplateStat
                    |  {Annotation [nl]} {Modifier [nl]} EnumCase
EnumCase          ::=  ‘case’ id ClassConstr [‘extends’ {ConstrApp}_',']
                    |  'case' {id}_','
```

### Scopes

```ebnf
Block             ::=  {BlockStat}_{semi}
                    |  CaseClauses
TemplateBody      ::=  ':' INDENT {TemplateStat}_semi DEDENT
EnumBody          ::=  ':' INDENT {EnumStat}_semi DEDENT
CompilationUnit   ::=  {TemplateStat}_semi
```


### Predefined Functions

  pass
  assert