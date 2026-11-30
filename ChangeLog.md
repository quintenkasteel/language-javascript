# ChangeLog for `language-javascript`

## 0.9.0.0 -- Unreleased

### ✨ Shorthand properties with defaults (`CoverInitializedName`)
+ **`const { a = D } = o` parses**: a shorthand property with a default value
  (ES2015 `CoverInitializedName`) was a parse error, in every destructuring
  position (declarations, parameters, arrow parameters, assignment targets,
  `for`-`of` heads, `catch` parameters, nested patterns). It is the new
  `JSObjectProperty` constructor `JSPropertyIdentInit annot name eqAnnot default`.
  `a == b` / `a === b` / `a => b` are never taken for one.
+ The printer round-trips it (comments included), the minifier prints
  `{a=D}`, the formatted printer `{ a = D }`; the validator accepts it as a
  destructuring property and validates its default; tree-shaking declares the
  name and analyses the default (whose side effects count).
+ **API**: `JSObjectProperty` has a new constructor, so exhaustive matches on it
  need a case (hence the major version).

## 0.8.0.1

### 🐛 Comment / whitespace preservation
+ **Regex literals no longer desynchronise the comment scanner**: a quote, `//` or
  `/*` inside a regex literal (e.g. `/^["']|["']$/g`) was taken for a string or
  comment, dropping every later whitespace / comment annotation (rendered as
  `varw=v`). The scanner is now *parser-guided*: it receives the parser's token
  offsets and uses them to tell a regex literal from division exactly
  (`scanCommentsWithTokens`). A whitespace-only regex directly followed by `/`
  or `*` (`if (c) / /*2` versus `x = {} / /*c*/ 2`) is decided by whether a
  token starts right after it; a regex immediately followed by a comment
  (`if (c) / ///c` versus `a / ///c`) is decided by the regex literals in the
  parse (`scanCommentsGuided`, computed lazily). The previous-token heuristic
  is only used by the unguided `scanComments`. Strings and
  regexes never extend past a line end, Unicode whitespace (NBSP, BOM, LS, PS)
  and LS/PS-terminated line comments are recognised. The scan is linear: a
  would-be regex after a `/` is only measured up to the next token (a long line
  of divisions with an unclosed `[` used to take quadratic time).
+ Regex lexer: an escaped `]` no longer closes a character class and a regex body
  may not contain a line terminator (also not escaped), as in ECMAScript.
+ String literals accept a CRLF line continuation (`\` CR LF).
+ Trailing whitespace / comments at end of input re-render exactly (the trailing
  annotation is anchored at end of input).
+ Printer / parser annotation fixes found by the corpus round trip: whitespace
  before `.` in member access (`a\n  .b`), before `)` of `new F(...)`, before
  `)` of a parenthesised arrow parameter list and before `var`/`let`/`const` in
  `for (...)` heads is kept in place; `export * as ns from` no longer loses `as`;
  private class fields keep their `;` and `=` position; commas in
  `var`/`let`/`const` declarations, `for (...;` initialisers and named imports
  keep their annotation, so a comment before a comma stays before it.
+ `async` is a contextual keyword only: it parses as an ordinary identifier
  (`var async`, `f(async)`, `async ? a : b`), which typescript.js needs.
  `import()` re-renders as a call, the minifier keeps `for await` and `async m()`
  no longer gains a second space.

### 🧪 Tests
+ Lexical edge-case round trips (plain and detached) and a corpus round trip
  (`test/fixtures/roundtrip-corpus`, extendable with `LJS_CORPUS` and
  `LJS_NODE_CHECK=1`; see `scripts/corpus-roundtrip.sh`).

## 0.8.0.0 -- 2025-09-26

### ✨ New Features
+ **ES2021 Numeric Separators**: Full support for underscore (_) separators in all numeric literals:
  - Decimal literals: `1_000_000`, `3.14_15_92`
  - Binary literals: `0b1010_0001`, `0B1111_0000`
  - Octal literals: `0o755_123`, `0O644_777`
  - Hexadecimal literals: `0xFF_AA_BB`, `0xDEAD_BEEF`
  - BigInt literals: `123_456_789n`, `0xFF_AA_BBn`

+ **Multiple Output Formats**: New serialization formats for AST export:
  - **JSON Serialization**: Complete JSON export with `renderToJSON` function
  - **XML Serialization**: Structured XML output with `renderToXML` function
  - **S-Expression Serialization**: Lisp-style output with `renderToSExpr` function
  - All formats support complete AST representation with position and comment preservation

+ **Enhanced Error System**: Comprehensive parse error types with detailed diagnostics:
  - `InvalidNumericLiteral` for malformed numeric patterns
  - `InvalidPropertyAccess` for invalid property access patterns
  - `InvalidAssignmentTarget` for invalid assignment targets
  - `InvalidControlFlowLabel` for invalid break/continue labels
  - `MissingConstInitializer` for const declarations without initializers
  - `InvalidIdentifier` for malformed identifiers
  - `InvalidArrowParameter` for invalid arrow function parameters
  - `InvalidEscapeSequence` for malformed escape sequences
  - `InvalidRegexPattern` for invalid regex patterns
  - `InvalidUnicodeSequence` for malformed Unicode escapes
  - Error context and suggestions for better debugging experience

### 🔧 Improvements
+ **Enhanced String Escape Sequences**: Improved handling of escape sequences including forward slash (`\/`) and octal sequences
+ **Unicode Support**: Resolved Unicode character encoding issues for better international character handling (addresses GitHub issues related to Unicode parsing)
+ **Parser Robustness**: Removed overly restrictive lexer error patterns to better follow JavaScript lexical analysis rules
+ **Position Tracking**: Enhanced source position tracking with filename information in `TokenPosn`
+ **String Escape Module**: Made `Language.JavaScript.Parser.StringEscape` module publicly accessible for external use

### ⚠️ Breaking Changes
+ **ByteString → String Migration**: Complete migration from `ByteString` to `String` throughout the codebase
  - This affects all public APIs that previously used `ByteString` for JavaScript source code
  - Users should now pass `String` or `Text` values instead of `ByteString`
  - Pretty printer outputs now use `String` instead of `ByteString`
+ **Test Suite Reorganization**: Test fixtures moved to `test/fixtures/` directory
  - Affects users who relied on test files at the old locations

### 🐛 Bug Fixes & Resolved Issues
+ **Template Literal Parsing**: Fixed misrecognition of strings with backticks as template literals
+ **Parenthesized Expressions**: Resolved parsing issues with parenthesized identifiers in expressions  
+ **Lexer Escape Sequences**: Corrected lexer handling of various escaped character sequences
+ **Unicode Character Encoding**: Fixed Unicode character processing throughout the parser pipeline
+ **Validator Position Extraction**: Improved position handling in context-sensitive validation

### 🏗️ Internal Improvements
+ **Code Modernization**: Comprehensive refactoring following CLAUDE.md coding standards:
  - Lens usage for all record operations
  - Qualified imports throughout codebase  
  - Function size and complexity limits enforced
  - Enhanced error handling and validation
+ **Build System**: Updated Makefile with comprehensive development commands
+ **Test Coverage**: Expanded test suite with 85%+ coverage target:
  - **42 new JSON serialization tests** across 9 categories
  - **560+ XML serialization tests** covering all AST nodes
  - **498+ S-Expression tests** with complete validation
  - Enhanced unit tests for all lexer features including numeric separators
  - **ES2021 compliance tests** for modern JavaScript features
  - Improved property-based testing with better generators
  - Better golden test coverage with updated expectations
  - Comprehensive fuzzing and benchmark tests
  - **Negative test updates** for modern JavaScript error handling
+ **Documentation**: Complete Haddock documentation for all public APIs
+ **Linting**: Added comprehensive `.hlint.yaml` configuration

### 🧹 Cleanup  
+ Removed deprecated files: `.travis.yml`, `Setup.hs`, legacy test files
+ Removed outdated Unicode generation tools and coverage generation utilities
+ Cleaned up build artifacts and temporary files

### 📋 Development
+ **Build Configuration**: Improved cabal configuration to properly isolate build artifacts
+ **Code Quality**: Enforced consistent formatting and linting across entire codebase
+ **Performance**: Optimized parsing performance while maintaining code clarity

## 0.7.1.0 -- 2020-03-22
+ Add support for `async` function specifiers and `await` keyword.

## 0.7.0.0 -- 2019-10-10

+ Add support for (Ryan Hendrickson):
  - Destructuring in var declarations
  - `const` in for statements
  - ES6 property shorthand syntax
  - Template literals
  - Computed property names
  - Bare import declarations
  - Exotic parameter syntaxes
  - Generators and `yield`
  - Method definitions
  - classes
 `- super` keyword

## 0.6.0.13 -- 2019-06-17

+ Add support for (Cyril Sobierajewicz):
  - Unparenthesized arrow functions of one parameter
  - Export from declarations
  - Add back support for identifiers named `as`

## 0.6.0.12 -- 2019-05-03

+ Add support for for..of and friends (Franco Bulgarelli)
