{-# LANGUAGE OverloadedStrings #-}

module Test.PHP82Spec (php82Tests) where

import Control.Monad (forM_)
import Test.Tasty
import Test.Tasty.HUnit
import Data.Text (Text)
import Language.PHP

php82Tests :: TestTree
php82Tests = testGroup "PHP 8.2 Specifications"
  [ testCase "Readonly class definition" $ do
      let src = "<?php readonly class ImmutableUser { public string $name; }"
      case parseProgram "test.php" src of
        Left err -> assertFailure (show (formatParseError err))
        Right (Program _ stmts) -> case stmts of
          [StmtClass _ cd] -> do
            assertEqual "class name" "ImmutableUser" (let Ident _ n = className cd in n)
            assertBool "class is readonly" (classReadonly (classModifier cd))
          _ -> assertFailure "Expected StmtClass"

  , testCase "DNF types: (A&B)|C" $ do
      let src = "<?php function process((A&B)|C $param): void {}"
      case parseProgram "test.php" src of
        Left err -> assertFailure (show (formatParseError err))
        Right (Program _ stmts) -> case stmts of
          [StmtFunction _ fn] -> case funcParams fn of
            [p] -> case paramType p of
              Just (UnionType _ [DNFType _ [IntersectionType _ _], SimpleType _ _]) -> pure ()
              other -> assertFailure ("Unexpected type structure: " ++ show other)
            _ -> assertFailure "Expected 1 param"
          _ -> assertFailure "Expected StmtFunction"

  , testCase "DNF types: (A&B)|(C&D)" $ do
      let src = "<?php function process((A&B)|(C&D) $param): void {}"
      case parseProgram "test.php" src of
        Left err -> assertFailure (show (formatParseError err))
        Right (Program _ stmts) -> case stmts of
          [StmtFunction _ fn] -> case funcParams fn of
            [p] -> case paramType p of
              Just (UnionType _ [DNFType _ _, DNFType _ _]) -> pure ()
              other -> assertFailure ("Unexpected DNF type: " ++ show other)
            _ -> assertFailure "Expected 1 param"
          _ -> assertFailure "Expected StmtFunction"

  , testGroup "DNF types require parenthesized intersections inside unions (Issue #325)"
      [ testCase "rejects A&B|C in a parameter" $
          assertParsesFail "<?php function f(A&B|C $x) {}"
      , testCase "rejects A|B&C in a parameter" $
          assertParsesFail "<?php function g(A|B&C $x) {}"
      , testCase "rejects A&B|C in a return type" $
          assertParsesFail "<?php function h(): A&B|C {}"
      , testCase "rejects A|B&C in a property type" $
          assertParsesFail "<?php class K { public A|B&C $p; }"
      , testCase "rejects a parenthesized intersection inside another intersection" $
          assertParsesFail "<?php function f((A&B)&C $x) {}"
      , testCase "accepts a parenthesized intersection on the left of a union" $
          assertParsesOk "<?php function f((A&B)|C $x) {}"
      , testCase "accepts a parenthesized intersection on the right of a union" $
          assertParsesOk "<?php function f(C|(A&B) $x) {}"
      , testCase "accepts a DNF by-reference parameter" $
          assertParsesOk "<?php function f((A&B)|C &$x) {}"
      , testCase "accepts an intersection chain" $
          assertParsesOk "<?php function f(A&B&C $x) {}"
      , testCase "accepts an intersection by-reference parameter" $
          assertParsesOk "<?php function f(A&B &$x) {}"
      , testCase "accepts a DNF return type" $
          assertParsesOk "<?php function f(): (A&B)|null {}"
      ]

  , testCase "Union-typed by-reference parameters remain valid" $ do
      let src = "<?php function f(A|B &$x) {}"
      case parseProgram "test.php" src of
        Left err -> assertFailure (show (formatParseError err))
        Right (Program _ [StmtFunction _ fn]) -> case funcParams fn of
          [p] -> do
            assertBool "parameter is by-reference" (paramByRef p)
            case paramType p of
              Just (UnionType _ [SimpleType _ _, SimpleType _ _]) -> pure ()
              other -> assertFailure ("Unexpected parameter type: " ++ show other)
          _ -> assertFailure "Expected 1 param"
        other -> assertFailure ("Unexpected program: " ++ show other)

  , testCase "Standalone null, false, and true types" $ do
      let srcNull = "<?php function alwaysNull(): null { return null; }"
          srcFalse = "<?php function alwaysFalse(): false { return false; }"
          srcTrue = "<?php function alwaysTrue(): true { return true; }"
      assertParsesOk srcNull
      assertParsesOk srcFalse
      assertParsesOk srcTrue

  , testCase "Constants defined in traits" $ do
      let src = "<?php trait Loggable { public const LOG_LEVEL = 'INFO'; const DEFAULT_CHAN = 1; }"
      case parseProgram "test.php" src of
        Left err -> assertFailure (show (formatParseError err))
        Right (Program _ stmts) -> case stmts of
          [StmtTrait _ td] -> do
            assertEqual "trait name" "Loggable" (let Ident _ n = traitName td in n)
            assertEqual "member count" 2 (length (traitMembers td))
            case traitMembers td of
              [MemberConst c1, MemberConst c2] -> do
                assertEqual "const 1 visibility" (Just Public) (constVis c1)
                assertEqual "const 2 visibility" Nothing (constVis c2)
              _ -> assertFailure "Expected 2 MemberConst"
          _ -> assertFailure "Expected StmtTrait"

  , testCase "Readonly class property constraints (Issue #148)" $ do
      let rejected = [ "<?php readonly class C { public static int $x; }"
                     , "<?php readonly class C { protected static int $x; }"
                     , "<?php readonly class C { private static int $x; }"
                     , "<?php readonly class C { static int $x; }"
                     , "<?php readonly class C { static $x; }"
                     , "<?php readonly class C { public static $x; }"
                     , "<?php readonly class C { public $x; }"
                     , "<?php readonly class C { protected $x; }"
                     , "<?php readonly class C { private $x; }"
                     , "<?php readonly class C { var $x; }"
                     , "<?php readonly class C { public $x, $y; }"
                     , "<?php $c = new readonly class { public static int $x; };"
                     , "<?php $c = new readonly class { public $x; };"
                     ]
          accepted = [ "<?php readonly class C { public int $x; }"
                     , "<?php readonly class C { protected string $y = 'foo'; }"
                     , "<?php readonly class C { private ?float $z; }"
                     , "<?php readonly class C { public int $x, $y; }"
                     , "<?php readonly class C { public readonly int $x; }"
                     , "<?php $c = new readonly class { public int $x; };"
                     , "<?php class C { public static int $x; }"
                     , "<?php class C { public $x; }"
                     , "<?php class C { var $x; }"
                     , "<?php class C { static $x; }"
                     , "<?php $c = new class { public static int $x; };"
                     , "<?php $c = new class { public $x; };"
                     ]
      forM_ rejected $ \src ->
        case parseProgram "test.php" src of
          Left _ -> pure ()
          Right _ -> assertFailure ("expected parse failure for: " ++ show src)
      forM_ accepted $ \src ->
        case parseProgram "test.php" src of
          Left err -> assertFailure (show (formatParseError err))
          Right _ -> pure ()

  , testCase "Nullable shorthand rejected in union and intersection types (Issue #205)" $ do
      let rejected = [ "<?php function f(?int|string $x) {}"
                     , "<?php function g(int|?string $x) {}"
                     , "<?php function h(A&?B $x) {}"
                     ]
          accepted = [ "<?php function f(?int $x) {}"
                     , "<?php function f(int|string|null $x) {}"
                     , "<?php function f(?int &$x) {}"
                     , "<?php function f(A&B $x) {}"
                     , "<?php function f((A&B)|C $x) {}"
                     ]
      forM_ rejected $ \src ->
        case parseProgram "test.php" src of
          Left _ -> pure ()
          Right _ -> assertFailure ("expected parse failure for: " ++ show src)
      forM_ accepted $ \src ->
        case parseProgram "test.php" src of
          Left err -> assertFailure (show (formatParseError err))
          Right _ -> pure ()

  , testGroup "Compound and nullable type validation (Issues #429, #430, #431, #432, #453, #454, #455)"
      [ testCase "rejects true|false union (Issue #429)" $ do
          forM_
            [ "<?php function f(true|false $x) {}"
            , "<?php function f(false|true $x) {}"
            , "<?php function f(TRUE|FALSE $x) {}"
            , "<?php function f(true|int|false $x) {}"
            , "<?php function f((A&B)|true|false $x) {}"
            , "<?php function f(): true|false {}"
            , "<?php class C { public true|false $x; }"
            ]
            assertParsesFail
          forM_
            [ "<?php function f(?true $x) {}"
            , "<?php function f(?false $x) {}"
            , "<?php function f(true|null $x) {}"
            , "<?php function f(false|null $x) {}"
            , "<?php function f(true|int $x) {}"
            , "<?php function f(false|string $x) {}"
            , "<?php function f(bool $x) {}"
            , "<?php function f(?bool $x) {}"
            ]
            assertParsesOk

      , testCase "rejects non-nullable built-in types after ? (Issue #430)" $ do
          forM_
            [ "<?php function f(?null $x) {}"
            , "<?php function f(?NULL $x) {}"
            , "<?php function f(): ?void {}"
            , "<?php function f(): ?never {}"
            , "<?php function f(?mixed $x) {}"
            , "<?php class C { const ?null X = null; }"
            , "<?php $f = function (?null $x) {};"
            ]
            assertParsesFail
          forM_
            [ "<?php function f(?true $x) {}"
            , "<?php function f(?false $x) {}"
            , "<?php function f(?int $x) {}"
            , "<?php function f(?A $x) {}"
            , "<?php class C { public function f(): ?static {} }"
            , "<?php function f(null $x) {}"
            ]
            assertParsesOk

      , testCase "rejects standalone-only types in compound types (Issues #431, #432, #455)" $ do
          forM_
            [ "<?php function f(mixed&A $x) {}"
            , "<?php function f(A&mixed $x) {}"
            , "<?php function f(MIXED&A $x) {}"
            , "<?php function f((mixed&A)|int $x) {}"
            , "<?php function f(void|int $x) {}"
            , "<?php function f(never|int $x) {}"
            , "<?php function f((A&B)|never $x) {}"
            , "<?php function f(): void|int {}"
            , "<?php function f(): VOID|int {}"
            , "<?php function f(): never|int {}"
            , "<?php function f(): void&A {}"
            , "<?php function f(): never&A {}"
            , "<?php function f(mixed|int $x) {}"
            , "<?php function f(int|mixed $x) {}"
            , "<?php function f(MIXED|null $x) {}"
            , "<?php function f((A&B)|mixed $x) {}"
            , "<?php class C { const mixed|int X = 1; }"
            ]
            assertParsesFail
          forM_
            [ "<?php function f(mixed $x): mixed {}"
            , "<?php function f(mixed &$x): void {}"
            , "<?php function f(): never { throw new Exception(); }"
            ]
            assertParsesOk

      , testCase "rejects non-class built-in types in intersections (Issue #454)" $ do
          forM_
            [ "<?php function f(int&A $x) {}"
            , "<?php function f(A&string $x) {}"
            , "<?php function f(INT&A $x) {}"
            , "<?php function f(float&A $x) {}"
            , "<?php function f(bool&A $x) {}"
            , "<?php function f(true&A $x) {}"
            , "<?php function f(false&A $x) {}"
            , "<?php function f(null&A $x) {}"
            , "<?php function f(array&A $x) {}"
            , "<?php function f(callable&A $x) {}"
            , "<?php function f(iterable&A $x) {}"
            , "<?php function f(object&A $x) {}"
            , "<?php class C { function f(): static&A {} }"
            , "<?php function f((int&A)|C $x) {}"
            , "<?php function f((object&A)|C $x) {}"
            , "<?php $f = fn (int&A $x) => $x;"
            ]
            assertParsesFail
          forM_
            [ "<?php function f(A&B $x) {}"
            , "<?php function f(\\A&Foo\\B $x) {}"
            , "<?php function f(int &$x) {}"
            , "<?php function f(int &...$xs) {}"
            , "<?php class C { function f(self&A $x) {} }"
            , "<?php class C extends P { function f(parent&A $x) {} }"
            , "<?php class C { function f((self&A)|int $x) {} }"
            ]
            assertParsesOk

      , testCase "rejects duplicate and redundant types in compound types (Issue #453)" $ do
          forM_
            [ "<?php function f(int|string|int $x) {}"
            , "<?php function f(bool|true $x) {}"
            , "<?php function f(A&B&A $x) {}"
            , "<?php function f(int|INT $x) {}"
            , "<?php function f(A|a $x) {}"
            , "<?php function f(ÄA|Äa $x) {}"
            , "<?php function f(Foo\\Bar|foo\\bar $x) {}"
            , "<?php function f(A&a $x) {}"
            , "<?php function f(true|bool $x) {}"
            , "<?php function f(bool|false $x) {}"
            , "<?php function f(iterable|array $x) {}"
            , "<?php namespace Foo; function f(iterable|\\Traversable $x) {}"
            , "<?php namespace Foo; function f(iterable|(\\Traversable&A) $x) {}"
            , "<?php function f(object|A $x) {}"
            , "<?php function f(object|(A&B) $x) {}"
            , "<?php class C { function f(): object|static {} }"
            , "<?php function f((A&B)|(A&B) $x) {}"
            , "<?php function f((A&B)|(B&A) $x) {}"
            , "<?php function f((A&B)|A $x) {}"
            , "<?php function f(A|(A&B) $x) {}"
            , "<?php function f((A&B)|(A&B&C) $x) {}"
            , "<?php function f((A&A)|C $x) {}"
            ]
            assertParsesFail
          forM_
            [ "<?php function f(int|string $x) {}"
            , "<?php function f(int|float $x) {}"
            , "<?php function f((A&B)|(A&C) $x) {}"
            , "<?php function f(Ä|ä $x) {}"
            , "<?php function f(Ä&ä $x) {}"
            , "<?php function f((Ä&A)|(ä&A) $x) {}"
            , "<?php function f(object|array|null $x) {}"
            , "<?php function f(object|iterable|callable $x) {}"
            , "<?php function f(callable|\\Closure $x) {}"
            , "<?php namespace Foo; function f(A|\\A $x) {}"
            , "<?php namespace Foo; function f(A&\\A $x) {}"
            , "<?php namespace Foo; function f(iterable|Traversable $x) {}"
            , "<?php namespace Foo; use Bar\\A; function f(namespace\\A|A $x) {}"
            , "<?php class C { public function f(): self|static|null {} }"
            ]
            assertParsesOk
      ]

  , testCase "Reject default values on readonly properties (Issue #428)" $ do
      mapM_ assertParsesFail
        [ "<?php class C { public readonly int $x = 1; }"
        , "<?php readonly class C { public int $x = 1; }"
        , "<?php readonly class C { public readonly int $x = 1; }"
        , "<?php $c = new readonly class { public int $x = 1; };"
        , "<?php trait T { public readonly int $x = 1; }"
        , "<?php class C { public readonly ?int $x = null; }"
        , "<?php class C { public readonly int $x, $y = 1; }"
        ]
      mapM_ assertParsesOk
        [ "<?php class C { public readonly int $x; }"
        , "<?php readonly class C { public int $x; }"
        , "<?php class C { public int $x = 1; }"
        , "<?php class C { public function __construct(public readonly int $x = 1) {} }"
        , "<?php readonly class C { public function __construct(public int $x = 1) {} }"
        , "<?php $c = new readonly class { public function __construct(public int $x = 1) {} };"
        ]

  ]

assertParsesOk :: Text -> Assertion
assertParsesOk src = case parseProgram "test.php" src of
  Left err -> assertFailure (show (formatParseError err))
  Right _ -> pure ()

assertParsesFail :: Text -> Assertion
assertParsesFail src = case parseProgram "test.php" src of
  Left _ -> pure ()
  Right _ -> assertFailure ("Expected parse failure for: " ++ show src)
