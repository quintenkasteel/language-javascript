{-# LANGUAGE OverloadedStrings #-}

-- | Shorthand properties with a default value (ES2015 @CoverInitializedName@):
-- @const { a = D } = o@. They parse to 'JSPropertyIdentInit' wherever an
-- object is a destructuring pattern, print back unchanged, minify, format and
-- validate.
module Unit.Language.Javascript.Parser.Parser.CoverInitializedName
  ( testCoverInitializedName,
  )
where

import qualified Data.Either as Either
import Language.JavaScript.Parser
import Language.JavaScript.Parser.AST
  ( JSAST (..),
    JSCommaList (..),
    JSCommaTrailingList (..),
    JSExpression (..),
    JSObjectProperty (..),
    JSStatement (..),
    JSVarInitializer (..),
  )
import Language.JavaScript.Parser.Parser (parseStatement, showStrippedMaybe)
import qualified Language.JavaScript.Parser.Validator as Validator
import Language.JavaScript.Pretty.Formatted (formatJS, defaultStyle)
import Language.JavaScript.Process.Minify (minifyJS)
import Test.Hspec

testCoverInitializedName :: Spec
testCoverInitializedName = describe "Shorthand properties with defaults (CoverInitializedName):" $ do
  it "parse in declarations" $ do
    stmt "const {a = D} = o;" `shouldBe` "Right (JSAstStatement (JSConstant (JSVarInitExpression (JSObjectLiteral [JSPropertyIdentInit 'a' (JSIdentifier 'D')]) [JSIdentifier 'o'])))"
    stmt "let {a = 1, b} = o;" `shouldBe` "Right (JSAstStatement (JSLet (JSVarInitExpression (JSObjectLiteral [JSPropertyIdentInit 'a' (JSDecimal '1'),JSPropertyIdentRef 'b']) [JSIdentifier 'o'])))"
    stmt "var {a = f(x), ...rest} = o;" `shouldBe` "Right (JSAstStatement (JSVariable (JSVarInitExpression (JSObjectLiteral [JSPropertyIdentInit 'a' (JSMemberExpression (JSIdentifier 'f',JSArguments (JSIdentifier 'x'))),JSObjectSpread (JSIdentifier 'rest')]) [JSIdentifier 'o'])))"

  it "keep the structure of the default" $
    case parseStatement "const { a = D, b } = o;" "test" of
      Right (JSAstStatement (JSConstant _ (JSLOne (JSVarInitExpression (JSObjectLiteral _ (JSCTLNone (JSLCons (JSLOne (JSPropertyIdentInit _ "a" _ (JSIdentifier _ "D"))) _ (JSPropertyIdentRef _ "b"))) _) (JSVarInit _ (JSIdentifier _ "o")))) _) _) -> pure ()
      other -> expectationFailure ("expected a JSPropertyIdentInit for a = D, got: " ++ show other)

  it "parse in nested patterns, parameters, arrows, assignments and loop heads" $ do
    mapM_ parses
      [ "const {a: {b = 2}} = o;",
        "const [{a = 1}] = xs;",
        "function f({a = 1, b = a}) { return a + b; }",
        "var g = ({a = 1}) => a;",
        "var h = async ({a = 1}) => a;",
        "({a = 1} = o);",
        "for (const {a = 1} of xs) {}",
        "try {} catch ({message = 'x'}) {}",
        "const {a = b = 2} = o;",
        "const {a = () => 1} = o;",
        "const {a = {b: 1}} = o;"
      ]

  it "do not swallow comparisons or arrows" $ do
    stmt "x = {a: b == c};" `shouldContain` "JSPropertyNameandValue (JSIdentifier 'a') [JSExpressionBinary ('==',JSIdentifier 'b',JSIdentifier 'c')]"
    rejects "x = {a == b};"
    rejects "x = {a === b};"
    rejects "x = {a => b};"

  it "print back unchanged" $
    mapM_ roundTrip
      [ "const {a = D} = o;",
        "const { a = D, b } = o;",
        "const {a=1,b=2}=o;",
        "function f({ a = 1 }) {}",
        "({a = 1} = o);",
        "const {/*x*/a/*y*/=/*z*/1} = o;"
      ]

  it "minify" $ do
    minify " const { a = D , b = 1 } = o ; " `shouldBe` "const{a=D,b=1}=o"
    minify " function f ( { a = 1 } ) { return a ; } " `shouldBe` "function f({a=1}){return a}"

  it "format" $
    fmt "const {a=D,b}=o;" `shouldContain` "a = D, b"

  it "validate as destructuring patterns" $ do
    valid "const {a = D} = o;"
    valid "function f({a = 1}) { return a; }"
    valid "({a = 1} = o);"
  where
    stmt s = showStrippedMaybe (parseStatement s "src")
    parses s = case parse s "src" of
      Right _ -> pure ()
      Left err -> expectationFailure ("expected " ++ show s ++ " to parse: " ++ err)
    rejects s = case parse s "src" of
      Left _ -> pure ()
      Right ast -> expectationFailure ("expected " ++ show s ++ " not to parse, got: " ++ show ast)
    roundTrip s = case parse s "src" of
      Right ast -> renderToString ast `shouldBe` s
      Left err -> expectationFailure ("parse failed: " ++ err)
    minify s = either id (renderToString . minifyJS) (parse s "src")
    fmt s = either id (formatJS defaultStyle) (parse s "src")
    valid s = case parse s "src" of
      Right ast -> Either.isRight (Validator.validate ast) `shouldBe` True
      Left err -> expectationFailure ("parse failed: " ++ err)
