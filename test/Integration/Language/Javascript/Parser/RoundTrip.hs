module Integration.Language.Javascript.Parser.RoundTrip
  ( testRoundTrip,
    testES6RoundTrip,
  )
where

import qualified Data.List as List
import Language.JavaScript.Parser
import qualified Language.JavaScript.Parser.AST as AST
import System.Timeout (timeout)
import Test.Hspec

testRoundTrip :: Spec
testRoundTrip = describe "Roundtrip:" $ do
  it "multi comment" $ do
    testRT "/*a*/\n//foo\nnull"
    testRT "/*a*/x"
    testRT "/*a*/null"
    testRT "/*b*/false"
    testRT "true/*c*/"
    testRT "/*c*/true"
    testRT "/*d*/0x1234ff"
    testRT "/*e*/10000"
    testRT "/*x*/0o11"
    testRT "/*f*/\"hello\\nworld\""
    testRT "/*g*/'hello\\nworld'"
    testRT "/*h*/this"
    testRT "/*i*//blah/"
    testRT "//j\nthis_"

  it "arrays" $ do
    testRT "/*a*/[/*b*/]"
    testRT "/*a*/[/*b*/,/*c*/]"
    testRT "/*a*/[/*b*/,/*c*/,/*d*/]"
    testRT "/*a*/[/*b/*,/*c*/,/*d*/x/*e*/]"
    testRT "/*a*/[/*b*/,/*c*/,/*d*/x/*e*/]"
    testRT "/*a*/[/*b*/,/*c*/x/*d*/,/*e*/,/*f*/x/*g*/]"
    testRT "/*a*/[/*b*/x/*c*/]"
    testRT "/*a*/[/*b*/x/*c*/,/*d*/]"

  it "object literals" $ do
    testRT "/*a*/{/*b*/}"
    testRT "/*a*/{/*b*/x/*c*/:/*d*/1/*e*/}"
    testRT "/*a*/{/*b*/x/*c*/}"
    testRT "/*a*/{/*b*/of/*c*/}"
    testRT "x=/*a*/{/*b*/x/*c*/:/*d*/1/*e*/,/*f*/y/*g*/:/*h*/2/*i*/}"
    testRT "x=/*a*/{/*b*/x/*c*/:/*d*/1/*e*/,/*f*/y/*g*/:/*h*/2/*i*/,/*j*/z/*k*/:/*l*/3/*m*/}"
    testRT "a=/*a*/{/*b*/x/*c*/:/*d*/1/*e*/,/*f*/}"
    testRT "z=/*a*/{/*b*/[/*c*/x/*d*/+/*e*/y/*f*/]/*g*/:/*h*/1/*i*/}"
    testRT "/*a*/{/*b*/a/*c*/(/*d*/x/*e*/,/*f*/y/*g*/)/*h*/{/*i*/}/*j*/}"
    testRT "/*a*/{/*b*/[/*c*/x/*d*/+/*e*/y/*f*/]/*g*/(/*h*/)/*i*/{/*j*/}/*k*/}"
    testRT "z=/*a*/{/*b*/*/*c*/a/*d*/(/*e*/x/*f*/,/*g*/y/*h*/)/*i*/{/*j*/}/*k*/}"

  it "miscellaneous" $ do
    testRT "/*a*/(/*b*/56/*c*/)"
    testRT "/*a*/true/*b*/?/*c*/1/*d*/:/*e*/2"
    testRT "/*a*/x/*b*/||/*c*/y"
    testRT "/*a*/x/*b*/&&/*c*/y"
    testRT "/*a*/x/*b*/|/*c*/y"
    testRT "/*a*/x/*b*/^/*c*/y"
    testRT "/*a*/x/*b*/&/*c*/y"
    testRT "/*a*/x/*b*/==/*c*/y"
    testRT "/*a*/x/*b*/!=/*c*/y"
    testRT "/*a*/x/*b*/===/*c*/y"
    testRT "/*a*/x/*b*/!==/*c*/y"
    testRT "/*a*/x/*b*/</*c*/y"
    testRT "/*a*/x/*b*/>/*c*/y"
    testRT "/*a*/x/*b*/<=/*c*/y"
    testRT "/*a*/x/*b*/>=/*c*/y"
    testRT "/*a*/x/*b*/**/*c*/y"
    testRT "/*a*/x /*b*/instanceof /*c*/y"
    testRT "/*a*/x/*b*/=/*c*/{/*d*/get/*e*/ foo/*f*/(/*g*/)/*h*/ {/*i*/return/*j*/ 1/*k*/}/*l*/,/*m*/set/*n*/ foo/*o*/(/*p*/a/*q*/) /*r*/{/*s*/x/*t*/=/*u*/a/*v*/}/*w*/}"
    testRT "x = { set foo(/*a*/[/*b*/a/*c*/,/*d*/b/*e*/]/*f*/=/*g*/y/*h*/) {} }"
    testRT "... /*a*/ x"

    testRT "a => {}"
    testRT "(a) => { a + 2 }"
    testRT "(a, b) => {}"
    testRT "(a, b) => a + b"
    testRT "() => { 42 }"
    testRT "(...a) => a"
    testRT "(a=1, b=2) => a + b"
    testRT "([a, b]) => a + b"
    testRT "({a, b}) => a + b"

    testRT "function (...a) {}"
    testRT "function (a=1, b=2) {}"
    testRT "function ([a, ...b]) {}"
    testRT "function ({a, b: c}) {}"

    testRT "/*a*/function/*b*/*/*c*/f/*d*/(/*e*/)/*f*/{/*g*/yield/*h*/a/*i*/}/*j*/"
    testRT "function*(a, b) { yield a ; yield b ; }"

    testRT "/*a*/`<${/*b*/x/*c*/}>`/*d*/"
    testRT "`\\${}`"
    testRT "`\n\n`"
    testRT "{}+``"
  --  https://github.com/erikd/language-javascript/issues/104

  it "statement" $ do
    testRT "if (1) {}"
    testRT "if (1) {} else {}"
    testRT "if (1) x=1; else {}"
    testRT "do {x=1} while (true);"
    testRT "do x=x+1;while(x<4);"
    testRT "while(true);"
    testRT "for(;;);"
    testRT "for(x=1;x<10;x++);"
    testRT "for(var x;;);"
    testRT "for(var x=1;;);"
    testRT "for(var x;y;z){}"
    testRT "for(x in 5){}"
    testRT "for(var x in 5){}"
    testRT "for(let x;y;z){}"
    testRT "for(let x in 5){}"
    testRT "for(let x of 5){}"
    testRT "for(const x;y;z){}"
    testRT "for(const x in 5){}"
    testRT "for(const x of 5){}"
    testRT "for(x of 5){}"
    testRT "for(var x of 5){}"
    testRT "var x=1;"
    testRT "const x=1,y=2;"
    testRT "continue;"
    testRT "continue x;"
    testRT "break;"
    testRT "break x;"
    testRT "return;"
    testRT "return x;"
    testRT "with (x) {};"
    testRT "abc:x=1"
    testRT "switch (x) {}"
    testRT "switch (x) {case 1:break;}"
    testRT "switch (x) {case 0:\ncase 1:break;}"
    testRT "switch (x) {default:break;}"
    testRT "switch (x) {default:\ncase 1:break;}"
    testRT "var x=1;let y=2;"
    testRT "var [x, y]=z;"
    testRT "let {x: [y]}=z;"
    testRT "let yield=1"

  it "module" $ do
    testRTModule "import  def  from 'mod'"
    testRTModule "import  def  from   \"mod\";"
    testRTModule "import   * as foo  from   \"mod\"  ; "
    testRTModule "import  def, * as foo  from   \"mod\"  ; "
    testRTModule "import  { baz,  bar as   foo }  from   \"mod\"  ; "
    testRTModule "import  def, { baz,  bar as   foo }  from   \"mod\"  ; "

    testRTModule "export   {};"
    testRTModule "  export {}   ;  "
    testRTModule "export {  a  ,  b  ,  c  };"
    testRTModule "export {  a, X   as B,   c }"
    testRTModule "export   {}  from \"mod\";"
    testRTModule "export * from 'module';"
    testRTModule "export   *   from   \"utils\"   ;"
    testRTModule "export * from './relative/path';"
    testRTModule "export * from '../parent/module';"
    testRTModule "export const a = 1 ; "
    testRTModule "export function f () {  } ; "
    testRTModule "export function * f () {  } ; "
    testRTModule "export   class Foo\nextends Bar\n{ get a () { return 1 ; }  static b ( x,y ) {} ; }   ; "

  -- Regression: the comment/whitespace re-scanner used to treat a quote inside
  -- a regex literal as a string delimiter, inverting its string state for the
  -- rest of the input and dropping every later comment / whitespace annotation
  -- (rendered as `varw=v`, `function_f(`). Comments make that loss visible in a
  -- plain round trip; 'testRTDetached' also catches lost whitespace.
  it "regex literals containing quotes, slashes and comment-like text" $ do
    let fontFamily = "out.fontFamily = first.trim().replace(/^[\"']|[\"']$/g, '');\n/*a*/ var w = v.toLowerCase(); // b\nvar z = 1;"
    testRT fontFamily
    testRTDetached fontFamily
    testRT "x = s.replace(/'/g, \"\") /*a*/ ;\n/*b*/ var y = 1;"
    testRT "x = s.replace(/\"/g, '') /*a*/ ;\n/*b*/ var y = 1;"
    testRT "x = /[/*'\"]+/g.test(s) /*a*/ ; // b\nvar y = 1;"
    testRT "x = /[\\]/'\"]/.test(s) /*a*/ ; // b\nvar y = 1;"
    testRT "x = /a\\/'b/i /*a*/ ; // b\nvar y = 1;"
    testRT "function f() { return /'/g /*a*/ ; }\n/*b*/ var y = 1;"
    testRT "switch (k) { case /'/.source: /*a*/ break; }\n/*b*/ var y = 1;"
    testRT "if (/\"/.test(s)) { /*a*/ y = typeof /'/ ; }\n/*b*/ var z = 1;"
    testRTDetached "x = s.split(/[\"',]/);\n    var  a = 1;\n    var  b = '\"';"

  it "division is not mistaken for a regex literal" $ do
    testRT "x = a / b /*a*/ / c; // b\nvar y = 'q';"
    testRT "x = (a + 1) / 2 /*a*/ ; y = arr[0] / 4; // '\nvar z = \"q\";"
    testRT "x = a.return / 2 /*a*/ ; y = 3 / 4 / 5; // '\nvar z = 1;"
    testRT "x = i++ / 2 /*a*/ ; y = 1.5 / x; // '\nvar z = 1;"
    testRTDetached "var  r = a / b / c;\nvar  s = '\"';"

  it "template literals containing quotes, regexes and comments" $ do
    testRT "x = `it's \"q\"` /*a*/ ;\n/*b*/ var y = 'z';"
    testRT "x = `a ${ s.replace(/'/g, '') /*a*/ } b` /*c*/ ;\n/*d*/ var y = 1;"
    testRT "x = `a ${ `n ${ /*a*/ q } '` } \"` /*b*/ ;\n/*c*/ var y = 1;"
    testRT "x = `${ { a: 1 }.a /*a*/ }` /*b*/ ;\n/*c*/ var y = 1;"
    testRTDetached "var  t = `it's ${ s.replace(/\"/g, '') } \"`;\nvar  u = 2;"

  -- Every case below ends in a canary: a quote / comment / double-spaced
  -- declaration after the interesting construct, so that any desync of the
  -- comment scanner (a regex taken for division or vice versa) shows up as a
  -- lost comment or glued tokens, in both the plain and the detached render.
  describe "regex literal vs division (comment scanner)" $ do
    it "after '}': block end is a regex, object literal end divides" $ do
      testRTBoth "if (a) {}\n/'/.test(s) && f(); /*c*/ var  y = \"'\";"
      testRTBoth "function f() {}\n/\"/g.exec(s); // c\nvar  y = '\"';"
      testRTBoth "x = { valueOf() { return 4 } } / 2; // '\nvar  y = \"'\";"
      testRTBoth "x = `${a}` / 2 / `${b}`; // '\nvar  y = \"'\";"

    it "after ')': if / while / for heads are followed by a regex, calls divide" $ do
      testRTBoth "if (ok) /'/.test(s) ? a() : b(); /*c*/ var  y = \"'\";"
      testRTBoth "while (i--) /\"/g.exec(s); // c\nvar  y = '\"';"
      testRTBoth "for (;;) /'/.exec(s); /*c*/ var  y = \"'\";"
      testRTBoth "x = f(a) / 2 / g(b); // '\nvar  y = \"'\";"
      testRTBoth "x = (a) / (b) /*'*/ / (c); var  y = \"'\";"

    it "newlines: no ASI before '/', ASI after return" $ do
      testRTBoth "x = a\n/2/1; /*'*/ var  y = \"'\";"
      testRTBoth "x = a\n/ b /\nc; // '\nvar  y = \"'\";"
      testRTBoth "function f() { return\n/'/.test(s) } /*c*/ var  y = \"'\";"
      testRTBoth "x = 1\n;/'/.test(s); /*c*/ var  y = \"'\";"

    it "HTML-like comment openers are operators (Annex B comments are not implemented)" $ do
      testRTBoth "x = a </'/.source.length; // c\nvar  y = \"'\";"
      testRTBoth "x = a <!--b; /*'*/ var  y = \"'\";"
      testRTBoth "x = a-->b; // '\nvar  y = \"'\";"
      testRTBoth "x = \"</script><!--\" + '-->'; /*c*/ var  y = \"'\";"

    it "regex bodies containing comment openers" $ do
      testRTBoth "x = /a\\/\\/b/.test(s); /*'*/ var  y = \"'\";"
      testRTBoth "x = /[/*]/.test(s) /*'*/; var  y = \"'\";"
      testRTBoth "x = /\\/*/g; // c\nvar  y = \"'\";"
      testRTBoth "x = /a*\\//.test(s); // '\nvar  y = \"'\";"

    it "division followed by a comment" $ do
      testRTBoth "x = a / /*c*/ b; var  y = \"'\";"
      testRTBoth "x = a / // c '\n  b; var  y = \"'\";"
      testRTBoth "x /= /*c*/ 2; y = /=/.test(s); // '\nvar  z = 1;"
      testRTBoth "x = /a/ /*'*/; var  y = \"'\";"
      testRTBoth "x = / /*2 /*'*/; var  y = \"'\";"

    it "whitespace regex vs division before a comment opener, decided by tokens" $ do
      -- Regex after ')' / '}' and division after an object literal: the
      -- previous-token heuristic gets each of these wrong, and a wrong
      -- guess either opens a phantom block comment that swallows the rest
      -- of the input or drops a real one.
      testRTBoth "if (c) / /*2;\nvar  y = \"'\";"
      testRTBoth "if (c) / /*2;\nvar  y = 1; /* later */ var  z = \"'\";"
      testRTBoth "x = {}\n/ /*c*/ 2;\nvar  y = \"'\";"
      testRTBoth "x = {}\n/ // c\n2;\nvar  y = \"'\";"
      testRTBoth "if (c) / // 2;\nvar  y = \"'\";"
      testRTBoth "x = / /**2;\nvar  y = \"'\";"
      testRTBoth "a.b /= /*c*/ 2; if (a) /= /*2;\nvar  y = \"'\";"
      -- Same token offsets in both readings: decided by the parser's regexes.
      testRTBoth "x = 1; if (c) / ///c\n2;\nvar  y = \"'\";"
      testRTBoth "x = {}\n/ ///c\n2;\nvar  y = \"'\";"
      testRTBoth "x = a / ///c '\n2;\nvar  y = \"'\";"
      testRTBoth "x = / ///c '\n;\nvar  y = \"'\";"

    it "unicode: escapes, u / v flags, identifiers and whitespace" $ do
      testRTBoth "x = /\\u{1F600}[\"']/u.test(s) /*a*/; var  y = \"'\";"
      testRTBoth "x = /[\\p{L}--[\"']]/v.test(s) /*a*/; var  y = \"'\";"
      testRTBoth "var  caf\233 = 1; // '\nvar  \252 = caf\233 / 2 / 1; var  y = \"'\";"
      testRTBoth "var\160x = /'/g;\160var\160 y = \"'\";"
      testRTBoth "var  x = 1;\8232var  y = /'/g; // c\8233var  z = \"'\";"

    it "templates nested in ${} with regexes and strings" $ do
      testRTBoth "x = `a ${ `b ${ /'/.test(s) ? \"`\" : '}' } c` } d` /*e*/; var  y = \"'\";"
      testRTBoth "x = `${ a / 2 } ${ /}/.source } ${ '{' }`; // '\nvar  y = \"'\";"

    it "string escapes and line continuations" $ do
      testRTBoth "x = 'it\\'s' + \"say \\\"hi\\\"\" + '\\\\' /*a*/; var  y = \"'\";"
      testRTBoth "x = 'a\\\nb' + \"c\\\r\nd\"; // '\nvar  y = \"'\";"

    it "CRLF line endings, trailing newline" $
      testRTBoth "var  a = 1;\r\n// c '\r\nvar  b = /'/g;\r\n/*d*/ var  c = \"'\";\r\n"

    it "hashbang" $ do
      testRT "#!/usr/bin/env node\nvar  x = /'/g; // c\nvar  y = \"'\";"
      testRT "#!/usr/bin/env node '\r\nvar  x = 1; /*c*/ var  y = \"'\";"

    it "unary plus / minus runs and division chains keep their spacing" $ do
      testRTBoth "x = a+ +b - -c; // '\nvar  y = \"'\";"
      testRTBoth "x = a + ++b - --c; /*'*/ var  y = \"'\";"
      testRTBoth "x = a++ / 2 + b-- / 3; // '\nvar  y = \"'\";"
      testRTBoth "x = a / b / c; /*'*/ var  y = \"'\";"

    it "keywords as property names divide" $ do
      testRTBoth "x = obj.return / 2 / obj.typeof; // '\nvar  y = \"'\";"
      testRTBoth "x = obj.in / 2 + obj.yield / 1 + obj?.delete / 3; // '\nvar  y = \"'\";"
      testRTBoth "x = typeof /'/ + void /\"/; // c\nvar  y = \"'\";"

    it "yield / await / arrow bodies" $ do
      testRTBoth "function* g() { yield /'/g; /*a*/ yield /\"/; }\nvar  y = \"'\";"
      testRTBoth "async function f() { await /'/.test(s); } // c\nvar  y = \"'\";"
      testRTBoth "const f = () => /'/g; // c\nconst  g = x => x / 2 / 1; /*'*/ var  y = \"'\";"
      testRTBoth "const h = (a) => { return /\"/.test(a) }; // '\nvar  y = \"'\";"

    it "the parser rejects line terminators inside a regex body" $ do
      parse "x = /a\\\nb/;" "test" `shouldSatisfy` isLeft
      parse "x = /[a\\\nb]/;" "test" `shouldSatisfy` isLeft
      parse "x = /a\8232b/;" "test" `shouldSatisfy` isLeft

    -- Every '/' on a line used to have its would-be regex literal measured
    -- to the line end when a '[' opened a class that never closed, making
    -- the scan quadratic in the line length (minutes for these inputs). The
    -- scan now stops at the next token, so both finish in well under the
    -- limit; the round trip also checks the result.
    it "stays linear on long lines of divisions whose would-be regex never closes" $ do
      let quoteClass = "x=a" ++ concat (replicate 60000 "/\"[\"/b") ++ ";\n"
          openClass = "x=" ++ concat (replicate 30000 "a/[") ++ "0" ++ concat (replicate 30000 "\n]") ++ ";\n"
      done <- timeout (20 * 1000000) (testRT quoteClass >> testRT openClass)
      done `shouldBe` Just ()

  -- Found by the corpus round trip: each annotation must be rendered before
  -- the token it belongs to, and no token may be dropped.
  describe "async as an identifier" $ do
    it "async outside the async function / arrow / method forms" $ do
      testRTBoth "x = async ? a() : b() ;\nvar  y = 1;"
      testRTBoth "f(envBinding, async) ; var async = 1 ; async ( 1 ) ;"
      testRTBoth "o = { async : 1 , async , async m ( ) { } } ;"
    it "async forms are still parsed" $ do
      testRTBoth "async function f ( ) { await x ; }"
      testRTBoth "x = async ( a ) => a ; y = async a => a ; z = async function ( ) { } ;"
  describe "annotation placement" $ do
    it "whitespace before '.' of a member access" $ do
      testRTBoth "x = str\n  .replace(/'/g, '') // c\n  .trim ( ) ;\nvar  y = 1;"
      testRTBoth "x = a . b . c ( ) . d ;"
      testRTBoth "class A { #p = 1; m() { return this\n  .#p; } }"
    it "whitespace before ')' of new F(...)" $
      testRTBoth "throw new Error(\n    'msg'\n  );\nvar  y = 1;"
    it "whitespace before ')' of an arrow parameter list" $
      testRTBoth "x = (\n  a,\n  b\n) => a ;"
    it "comments and whitespace before ',' in declaration, for-init and import lists" $ do
      testRTBoth "var a = 1 /*c*/ , b = 2 ;\nlet c = 1 // c\n, d ;\nconst e = 1  ,  f = 2 ;"
      testRTBoth "for ( var i = 0 /*c*/ , j = 1 ; ; ) break ; for ( i = 0 /*c*/ , j = 1 ; ; ) break ;"
      testRTBoth "for ( let i = 0 /*c*/ , j = 1 ; ; ) break ; for ( const k = 0 /*c*/ , l = 1 ; ; ) break ;"
      testRTModule "import { a /*c*/ , b } from 'm' ;\nimport d , { e // c\n, f } from 'm' ;"
    it "whitespace before var / let / const in a for head" $ do
      testRTBoth "for ( var i = 0 ; i < 1 ; i ++ ) { }"
      testRTBoth "for ( let k in o ) { } for ( const v of a ) { }"
      testRTBoth "async function f ( ) { for await ( const y of z ) { } }"
    it "dynamic import keeps its parentheses" $ do
      testRTBoth "x = import('m') ;"
      testRTBoth "x = import ( 'm' ) . then ( f ) ;"
    it "export * as keeps 'as'" $
      testRTModule "export * as ns from 'm' ;"
    it "private class fields keep '=' and ';'" $ do
      testRTBoth "class A { #x = 1 ; #y ; z = 2 ; static #q = 3 ; }"
      testRTBoth "class A { #x = 1; #y = 2 }"
    it "comments before ',' in declaration, for-init and import lists" $ do
      testRTBoth "var a = 1//c\n, b = 2;\nvar  y = /'/;"
      testRTBoth "var a = 1 /*c*/ , b ; let c = 1 /*c*/ , d ; const e = 1 /*c*/ , f = 2 ;"
      testRTBoth "for (var i = 0 /*c*/ , j = 1; ;) break; for (i = 0 /*c*/ , j = 1; ;) break;"
      testRTBoth "var s = /\"/i//c'\n, t = [/'/]/*x*/;"
      testRTModule "import {a /*c*/ , b} from 'm' ;\nimport d, {e //c\n, f} from 'm' ;"
    it "trailing whitespace and comments at end of input" $ do
      testRTBoth "var  x = 1;\n    "
      testRTBoth "f ( ) ;\n  // trailing\n"
      testRTModule "export const a = 1 ;\n\n  /* end */\n"

-- | Plain and detached round trip of the same source.
testRTBoth :: String -> Expectation
testRTBoth str = testRT str >> testRTDetached str

isLeft :: Either a b -> Bool
isLeft = either (const True) (const False)

testRT :: String -> Expectation
testRT str = testRTWith (\s -> parse s "test") str

-- | Round trip whose output may not lean on token positions: the statements
-- are rendered after an unrelated multi-line prefix (parsed separately), so the
-- printer's position cursor is already past every original position and only
-- the whitespace / comment annotations can reproduce the layout. This is how
-- callers that splice parsed statements into generated code render them.
testRTDetached :: String -> Expectation
testRTDetached str =
  case (parse prefix "prefix", parse ('\n' : str) "test") of
    (Right (AST.JSAstProgram pre _), Right (AST.JSAstProgram ss annot)) ->
      renderToString (AST.JSAstProgram (pre ++ ss) annot) `shouldBe` (prefix ++ "\n" ++ str)
    (Left err, _) -> expectationFailure ("Parse failed: " ++ err)
    (_, Left err) -> expectationFailure ("Parse failed: " ++ err)
    _ -> expectationFailure "expected programs"
  where
    prefix = List.intercalate "\n" (replicate 40 "var prefixLine = 0;")

testRTModule :: String -> Expectation
testRTModule str = testRTWith (\s -> parseModule s "test") str

testRTWith :: (String -> Either String AST.JSAST) -> String -> Expectation
testRTWith f str = case f str of
  Right ast -> renderToString ast `shouldBe` str
  Left err -> expectationFailure ("Parse failed: " ++ err)

-- Additional supported round-trip tests for comprehensive coverage
testES6RoundTrip :: Spec
testES6RoundTrip = describe "ES6+ Round-trip Coverage:" $ do
  it "class declarations and expressions" $ do
    testRT "class A {}"
    testRT "class A extends B {}"
    testRT "class A { constructor() {} }"
    testRT "class A { method() {} }"
    testRT "class A { static method() {} }"
    testRT "class A { get prop() { return 1; } }"
    testRT "class A { set prop(x) { this.x = x; } }"

  it "optional chaining and nullish coalescing" $ do
    testRT "obj?.prop"
    testRT "obj?.method?.()"
    testRT "obj?.[key]"
    testRT "x ?? y"
    testRT "x?.y ?? z"

  it "template literals with expressions" $ do
    testRT "`Hello ${name}!`"
    testRT "`Line 1\nLine 2`"
    testRT "`Nested ${`inner ${x}`}`"
    testRT "tag`template`"
    testRT "tag`Hello ${name}!`"

  it "generator and iterator patterns" $ do
    testRT "function* gen() { yield* other(); }"
    testRT "function* gen() { yield 1; yield 2; }"
    testRT "(function* () { yield 1; })"
