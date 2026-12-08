{-# LANGUAGE OverloadedStrings #-}

module Test.PHP84Spec (php84Tests) where

import Control.Monad (forM, forM_)
import qualified Data.Text as T
import Test.Tasty
import Test.Tasty.HUnit
import Language.PHP

php84Tests :: TestTree
php84Tests = testGroup "PHP 8.4 Specifications"
  [ testCase "Property hooks: get arrow and set block" $ do
      let src = "<?php class Book { public string $title { get => $this->rawTitle; set(string $value) { $this->rawTitle = trim($value); } } }"
      case parseProgram "test.php" src of
        Left err -> assertFailure (show (formatParseError err))
        Right (Program _ stmts) -> case stmts of
          [StmtClass _ cd] -> case classMembers cd of
            [MemberProperty pd] -> do
              assertEqual "property hook count" 2 (length (propHooks pd))
              case propHooks pd of
                [hGet, hSet] -> do
                  assertEqual "hook 1 type" HookGet (hookType hGet)
                  assertBool "hook 1 is not final" (not (hookFinal hGet))
                  assertBool "hook 1 is expression" (case hookBody hGet of HookExpr _ -> True; _ -> False)
                  assertEqual "hook 2 type" HookSet (hookType hSet)
                  assertBool "hook 2 is not final" (not (hookFinal hSet))
                  assertBool "hook 2 is block" (case hookBody hSet of HookBlock _ -> True; _ -> False)
                  assertBool "hook 2 has param" (case hookParam hSet of Just (VarName _ "value", Just (SimpleType _ _)) -> True; _ -> False)
                _ -> assertFailure "Expected 2 hooks"
            _ -> assertFailure "Expected MemberProperty"
          _ -> assertFailure "Expected StmtClass"

  , testGroup "Comments after properties stay unique across prints (Issue #390)"
      [ testCase (propertyLabel ++ "/" ++ commentLabel ++ "/" ++ memberLabel) $ do
          let src = "<?php " <> declaration <> " { " <> property <> "\n" <> comment <> "\n" <> memberSource <> " }"
              check remaining previous input = case parseProgram "test.php" input of
                Left err -> assertFailure (show (formatParseError err))
                Right ast@(Program _ stmts) -> do
                  let members = case stmts of
                        [StmtInterface _ decl] -> ifaceMembers decl
                        [StmtClass _ decl] -> classMembers decl
                        _ -> []
                  case members of
                    [_, member] -> annTrivia (annotation member) @?= [trivia]
                    _ -> assertFailure ("Unexpected members: " ++ show members)
                  let output = prettyPrint ast
                  T.count comment output @?= 1
                  case previous of
                    Just printed -> output @?= printed
                    Nothing -> pure ()
                  if remaining > (0 :: Int)
                    then check (remaining - 1) (Just output) output
                    else pure ()
          check 3 Nothing src
      | (propertyLabel, declaration, property) <-
          [ ("abstract hook", "interface I", "public string $a { get; }")
          , ("concrete hook", "class C", "public string $a { get => 'a'; }")
          , ("ordinary property control", "class C", "public string $a = '';")
          ]
      , (commentLabel, comment, trivia) <-
          [ ("docblock", "/** doc */", DocBlock " doc ")
          , ("line comment", "// line", CommentLine " line")
          ]
      , (memberLabel, memberSource) <-
          [ ("method", if declaration == "interface I" then "public function f(): void;" else "public function f(): void {}")
          , ("property", if declaration == "interface I" then "public string $b { get; }" else "public string $b;")
          ]
      ]

  , testCase "constructor-promoted property hooks parse and round-trip (Issue #426)" $ do
      let accepted =
            [ "<?php class C { public function __construct(public int $x { get => $this->x; }) {} }"
            , "<?php class C { public function __construct(public int $x { set { $this->x = $value; } }) {} }"
            , "<?php class C { public function __construct(public int $x { final get => $this->x; }) {} }"
            , "<?php class C { public function __construct(public int $x { #[A] get => $this->x; }) {} }"
            -- A hook list alone promotes the parameter.
            , "<?php class C { public function __construct($x { get => 1; }) {} }"
            , "<?php class C { public function __construct(final int $x { get => 1; }) {} }"
            , "<?php class C { public function __construct(public int $x = 1 { &get => $this->x; set(int|string $v) {} }, public int $y { set => $value; },) {} }"
            , "<?php trait T { public function __construct(private int &$x { get => 1; }) {} }"
            , "<?php $o = new class { public function __construct(public int $x { get => 1; }) {} };"
            ]
      forM_ accepted $ \src ->
        case parseProgram "test.php" src of
          Left err -> assertFailure ("unexpected parse failure for: " ++ show src ++ ": " ++ show (formatParseError err))
          Right prog -> case parseProgram "test.php" (prettyPrint prog) of
            Left err -> assertFailure ("reparsing printed output failed: " ++ show (formatParseError err) ++ "\nprinted: " ++ show (prettyPrint prog))
            Right prog2 -> assertEqual "round-trip AST equal" (stripAnnotations prog) (stripAnnotations prog2)

  , testCase "constructor-promoted property hooks keep PHP's rejections (Issue #426)" $ do
      let ctor params = "<?php class C { public function __construct(" <> params <> ") {} }"
          rejected =
            [ ("Hooked properties cannot be readonly", ctor "public readonly int $x { get => 1; }")
            , ("Hooked properties cannot be readonly", "<?php readonly class C { public function __construct(public int $x { get => 1; }) {} }")
            , ("Hooked properties cannot be readonly", "<?php $o = new readonly class { public function __construct(public int $x { get => 1; }) {} };")
            , ("Non-abstract property hook must have a body", ctor "public int $x { get; }")
            , ("Property hook list must not be empty", ctor "public int $x {}")
            , ("Cannot redeclare property hook \"get\"", ctor "public int $x { get => 1; get => 2; }")
            , ("Cannot declare variadic promoted property", ctor "int ...$x { get => 1; }")
            , ("Property cannot have type callable", ctor "callable $x { get => 1; }")
            , ("Cannot declare promoted property outside a constructor", "<?php function f($x { get => 1; }) {}")
            , ("Cannot declare promoted property outside a constructor", "<?php class C { function g(int $x { get => 1; }) {} }")
            , ("Cannot declare promoted property outside a constructor", "<?php $f = fn($x { get => 1; }) => 1;")
            , ("Cannot declare promoted property in an abstract constructor", "<?php abstract class C { abstract function __construct($x { get; }); }")
            , ("Cannot declare promoted property in an abstract constructor", "<?php interface I { function __construct($x { get; }); }")
            , ("Enums may not include properties", "<?php enum E { function __construct($x { get => 1; }) {} }")
            , ("Cannot use the 'final' modifier on a non-promoted parameter", ctor "final int $x")
            ]
      forM_ rejected $ \(message, src) ->
        case parseProgram "test.php" src of
          Left err ->
            assertBool ("expected " ++ show message ++ " for: " ++ show src ++ ", got " ++ show (formatParseError err))
              (maybe False (T.isInfixOf message) (errorCustom err))
          Right _ -> assertFailure ("expected rejection for: " ++ show src)

  , testCase "Reject duplicate property hooks within one declaration (Issue #278)" $ do
      let rejected =
            [ ("set", "<?php class C { public int $value { set {} set {} } }")
            , ("get", "<?php class C { public int $value { get => 1; get => 2; } }")
            , ("set", "<?php class C { public int $p { get => 1; set => 2; set => 3; } }")
            ]
          accepted =
            [ "<?php class C { public int $value { get => 1; set(int $v) {} } }"
            , "<?php class C { public int $first { get => 1; } public int $second { get => 2; } }"
            ]
      forM_ rejected $ \(hook, src) ->
        case parseProgram "test.php" src of
          Left err ->
            assertBool ("expected duplicate " ++ hook ++ " hook diagnostic for: " ++ show src)
              (maybe False (T.isInfixOf ("Cannot redeclare property hook \"" <> T.pack hook <> "\"")) (errorCustom err))
          Right _ -> assertFailure ("expected duplicate hook rejection for: " ++ show src)
      forM_ accepted $ \src ->
        case parseProgram "test.php" src of
          Left err -> assertFailure ("unexpected parse failure for: " ++ show src ++ ": " ++ show (formatParseError err))
          Right _ -> pure ()

  , testCase "Reject property hooks on static properties (Issue #327)" $ do
      let rejected =
            [ "<?php class C { public static int $x { get => 1; } }"
            , "<?php class C { static public int $x { set => $value; } }"
            , "<?php abstract class C { abstract public static int $x { get; } }"
            , "<?php interface I { public static int $x { get; } }"
            , "<?php trait T { public static int $x { get => 1; } }"
            , "<?php $o = new class { public static int $x { get => 1; } };"
            ]
      forM_ rejected $ \src ->
        case parseProgram "test.php" src of
          Left err ->
            assertBool ("expected static hook diagnostic for: " ++ show src)
              (maybe False (T.isInfixOf "Cannot declare hooks for static property") (errorCustom err))
          Right _ -> assertFailure ("expected static hook rejection for: " ++ show src)
      case parseProgram "test.php" "<?php class C { public static int $x = 1; public int $y { get => 1; } }" of
        Left err -> assertFailure ("unexpected parse failure: " ++ show (formatParseError err))
        Right _ -> pure ()

  , testCase "by-reference and attributed property hooks (Issue #116)" $ do
      let assertParses label src = case parseProgram "test.php" src of
            Left err -> assertFailure (label ++ " failed: " ++ show (formatParseError err))
            Right _ -> pure ()
      assertParses "by-reference get hook" "<?php class Foo { public int $x { &get => 1; } }"
      assertParses "final by-reference get hook" "<?php class Foo { public int $x { final &get => 1; } }"
      assertParses "attributed get hook" "<?php class Foo { public int $x { #[Example] get => 1; } }"
      case parseProgram "test.php" "<?php class Foo { public int $x { #[Example] final &get => 1; } }" of
        Left err -> assertFailure ("combined hook modifiers failed: " ++ show (formatParseError err))
        Right (Program _ [StmtClass _ (ClassDecl _ _ _ _ _ _ [MemberProperty pd])]) ->
          case propHooks pd of
            [hook] -> do
              assertEqual "hook attributes" 1 (length (hookAttrs hook))
              assertBool "hook is final" (hookFinal hook)
              assertBool "hook is by-reference" (hookByRef hook)
              assertEqual "hook type" HookGet (hookType hook)
            _ -> assertFailure "Expected one property hook"
        Right _ -> assertFailure "Expected one class property"
      case parseProgram "test.php" "<?php class Foo { public int $x { &set => 1; } }" of
        Left _ -> pure ()
        Right _ -> assertFailure "by-reference set hook should be rejected"

  , testCase "bodyless property hooks parse in interfaces and abstract classes (Issue #6)" $ do
      -- Interface: hooks with no bodies, each terminated by a semicolon.
      let ifaceSrc = "<?php interface HasName { public string $name { get; set; } }"
      case parseProgram "test.php" ifaceSrc of
        Left err -> assertFailure (show (formatParseError err))
        Right (Program _ stmts) -> case stmts of
          [StmtInterface _ id'] -> case ifaceMembers id' of
            [MemberProperty pd] -> case propHooks pd of
              [hGet, hSet] -> do
                assertEqual "hook 1 type" HookGet (hookType hGet)
                assertEqual "hook 2 type" HookSet (hookType hSet)
              _ -> assertFailure "Expected 2 hooks"
            _ -> assertFailure "Expected MemberProperty"
          _ -> assertFailure "Expected StmtInterface"
      -- Abstract class: abstract property with a single bodyless hook.
      let abstractSrc = "<?php abstract class Base { abstract public string $name { get; } }"
      case parseProgram "test.php" abstractSrc of
        Left err -> assertFailure (show (formatParseError err))
        Right (Program _ stmts) -> case stmts of
          [StmtClass _ cd] -> case classMembers cd of
            [MemberProperty pd] -> case propHooks pd of
              [hGet] -> assertEqual "hook type" HookGet (hookType hGet)
              _ -> assertFailure "Expected 1 hook"
            _ -> assertFailure "Expected MemberProperty"
          _ -> assertFailure "Expected StmtClass"
      -- Bodyless hook with an explicit parameter list.
      let paramSrc = "<?php abstract class Base { abstract public string $count { set(string $val); } }"
      case parseProgram "test.php" paramSrc of
        Left err -> assertFailure (show (formatParseError err))
        Right (Program _ stmts) -> case stmts of
          [StmtClass _ cd] -> case classMembers cd of
            [MemberProperty pd] -> case propHooks pd of
              [hSet] -> do
                assertEqual "hook type" HookSet (hookType hSet)
                assertBool "hook has param" (case hookParam hSet of Just (VarName _ "val", Just (SimpleType _ _)) -> True; _ -> False)
              _ -> assertFailure "Expected 1 hook"
            _ -> assertFailure "Expected MemberProperty"
          _ -> assertFailure "Expected StmtClass"

  , testCase "interface property hooks reject bodies and final modifier (Issue #189)" $ do
      let assertRejected label src = case parseProgram "test.php" src of
            Left _ -> pure ()
            Right _ -> assertFailure (label ++ " should have been rejected")
      assertRejected "get hook with expression body"
        "<?php interface Foo { public string $bar { get => 'bar'; } }"
      assertRejected "set hook with block body"
        "<?php interface Foo { public string $bar { set(string $v) { $this->bar = $v; } } }"
      assertRejected "final get hook"
        "<?php interface Foo { public string $bar { final get; } }"
      assertRejected "final set hook"
        "<?php interface Foo { public string $bar { get; final set; } }"

  , testCase "bodyless hooks round-trip through pretty printing (Issue #6)" $ do
      let src = "<?php interface I { public string $name { get; set; } }"
      case parseProgram "test.php" src of
        Left err -> assertFailure (show (formatParseError err))
        Right prog -> do
          let printed = prettyPrint prog
          case parseProgram "test.php" printed of
            Left err -> assertFailure ("reparsing printed output failed: " ++ show (formatParseError err) ++ "\nprinted: " ++ show printed)
            Right prog2 ->
              assertEqual "round-trip AST equal" (stripAnnotations prog) (stripAnnotations prog2)

  , testCase "property hooks retain final modifiers (Issue #49)" $ do
      let src = "<?php\nclass C {\n    public string $x {\n        final get => \"x\";\n        final set(string $value) {}\n    }\n}\n"
      case parseProgram "test.php" src of
        Left err -> assertFailure (show (formatParseError err))
        Right prog -> do
          case prog of
            Program _ [StmtClass _ cd] -> case classMembers cd of
              [MemberProperty pd] -> case propHooks pd of
                [hGet, hSet] -> do
                  assertEqual "get type" HookGet (hookType hGet)
                  assertBool "get is final" (hookFinal hGet)
                  assertEqual "set type" HookSet (hookType hSet)
                  assertBool "set is final" (hookFinal hSet)
                _ -> assertFailure "Expected 2 hooks"
              _ -> assertFailure "Expected MemberProperty"
            _ -> assertFailure "Expected StmtClass"
          let printed = prettyPrint prog
          assertBool ("prettyPrint should retain final get, got: " ++ show printed)
            ("final get" `T.isInfixOf` printed)
          assertBool ("prettyPrint should retain final set, got: " ++ show printed)
            ("final set" `T.isInfixOf` printed)
          case parseProgram "test.php" printed of
            Left err -> assertFailure ("reparsing printed output failed: " ++ show (formatParseError err) ++ "\nprinted: " ++ show printed)
            Right prog2 ->
              assertEqual "round-trip AST equal" (stripAnnotations prog) (stripAnnotations prog2)

  , testCase "bodyless hook with final modifier and parameter round-trips (Issue #6)" $ do
      let src = "<?php abstract class A { abstract public string $count { final set(string $val); } }"
      case parseProgram "test.php" src of
        Left err -> assertFailure (show (formatParseError err))
        Right prog -> do
          let printed = prettyPrint prog
          case parseProgram "test.php" printed of
            Left err -> assertFailure ("reparsing printed output failed: " ++ show (formatParseError err) ++ "\nprinted: " ++ show printed)
            Right prog2 ->
              assertEqual "round-trip AST equal" (stripAnnotations prog) (stripAnnotations prog2)

  , testCase "visibility modifiers on property hooks are rejected (Issue #50)" $ do
      let srcs = [ "<?php class C { public string $x { public get => \"x\"; } }"
                 , "<?php class C { public string $x { protected get => \"x\"; } }"
                 , "<?php class C { public string $x { private set(string $v) { } } }"
                 ]
      _ <- forM srcs $ \src ->
        case parseProgram "test.php" src of
          Left _ -> pure ()
          Right _ -> assertFailure ("expected parse failure for: " ++ show src)
      -- Hooks without a modifier, and with `final`, still parse.
      case parseProgram "test.php" "<?php class C { public private(set) string $x { final get => $this->x; } }" of
        Left err -> assertFailure (show (formatParseError err))
        Right _ -> pure ()

  , testCase "readonly properties cannot use hooks (Issue #82)" $ do
      let rejected = [ "<?php readonly class Account { public string $id { get => 'account'; } }"
                     , "<?php class Account { public readonly string $id { get => 'account'; } }"
                     ]
          accepted = "<?php class Account { public string $id { get => 'account'; } }"
      _ <- forM rejected $ \src ->
        case parseProgram "test.php" src of
          Left _ -> pure ()
          Right _ -> assertFailure ("expected parse failure for: " ++ show src)
      case parseProgram "test.php" accepted of
        Left err -> assertFailure (show (formatParseError err))
        Right _ -> pure ()

  , testCase "Asymmetric property visibility public private(set)" $ do
      let src = "<?php class Order { public private(set) string $status; protected private(set) int $id; }"
      case parseProgram "test.php" src of
        Left err -> assertFailure (show (formatParseError err))
        Right (Program _ stmts) -> case stmts of
          [StmtClass _ cd] -> case classMembers cd of
            [MemberProperty p1, MemberProperty p2] -> do
              assertEqual "p1 read vis" (Just Public) (propVis (propModifier p1))
              assertEqual "p1 write vis" (Just Private) (propWriteVis (propModifier p1))
              assertEqual "p2 read vis" (Just Protected) (propVis (propModifier p2))
              assertEqual "p2 write vis" (Just Private) (propWriteVis (propModifier p2))
            _ -> assertFailure "Expected 2 MemberProperty"
          _ -> assertFailure "Expected StmtClass"

  , testCase "Constructor promotion with asymmetric visibility" $ do
      let src = "<?php class Point { public function __construct(public private(set) int $x, public private(set) int $y) {} }"
      case parseProgram "test.php" src of
        Left err -> assertFailure (show (formatParseError err))
        Right (Program _ stmts) -> case stmts of
          [StmtClass _ cd] -> case classMembers cd of
            [MemberMethod md] -> case methodParams md of
              [p1, p2] -> do
                assertEqual "p1 read vis" (Just Public) (paramVis p1)
                assertEqual "p1 write vis" (Just Private) (paramWriteVis p1)
                assertEqual "p2 read vis" (Just Public) (paramVis p2)
                assertEqual "p2 write vis" (Just Private) (paramWriteVis p2)
              _ -> assertFailure "Expected 2 params"
            _ -> assertFailure "Expected MemberMethod"
          _ -> assertFailure "Expected StmtClass"

  , testCase "Untyped properties with asymmetric visibility require a type (Issue #344)" $ do
      let rejected =
            [ "<?php class C { public private(set) $x; }"
            , "<?php class C { public function __construct(public private(set) $x) {} }"
            ]
          accepted =
            [ "<?php class C { public private(set) int $x; }"
            , "<?php class C { public function __construct(public private(set) int $x) {} }"
            , "<?php class C { public $x; }"
            ]
      forM_ rejected $ \src ->
        case parseProgram "test.php" src of
          Left _ -> pure ()
          Right _ -> assertFailure ("expected untyped asymmetric property rejection for: " ++ show src)
      forM_ accepted $ \src ->
        case parseProgram "test.php" src of
          Left err -> assertFailure ("unexpected parse failure for: " ++ show src ++ ": " ++ show (formatParseError err))
          Right _ -> pure ()

  , testCase "Reject property declarations and constructor-promoted parameters where read visibility is weaker than set visibility (Issue #193)" $ do
      let rejectedProps =
            [ "<?php class Foo { private public(set) string $bar; }"
            , "<?php class Foo { protected public(set) string $baz; }"
            , "<?php class Foo { private protected(set) string $bar; }"
            , "<?php class Foo { public(set) private string $bar; }"
            , "<?php class Foo { public(set) protected string $baz; }"
            , "<?php class Foo { protected(set) private string $bar; }"
            ]
          rejectedParams =
            [ "<?php class Bar { public function __construct(private public(set) string $bar) {} }"
            , "<?php class Bar { public function __construct(protected public(set) string $bar) {} }"
            , "<?php class Bar { public function __construct(private protected(set) string $bar) {} }"
            , "<?php class Bar { public function __construct(public(set) private string $bar) {} }"
            , "<?php class Bar { public function __construct(public(set) protected string $bar) {} }"
            , "<?php class Bar { public function __construct(protected(set) private string $bar) {} }"
            ]
      forM_ (rejectedProps ++ rejectedParams) $ \src ->
        case parseProgram "test.php" src of
          Left err ->
            assertBool ("expected error message on: " ++ show src)
              (maybe False (T.isInfixOf "Visibility of property must not be weaker than set visibility") (errorCustom err))
          Right _ -> assertFailure ("expected parse failure for: " ++ show src)

      let validCases =
            [ "<?php class C { public public(set) string $a; }"
            , "<?php class C { protected protected(set) string $b; }"
            , "<?php class C { private private(set) string $c; }"
            , "<?php class C { public protected(set) string $d; }"
            , "<?php class C { public private(set) string $e; }"
            , "<?php class C { protected private(set) string $f; }"
            , "<?php class C { public(set) string $g; }"
            , "<?php class C { protected(set) string $h; }"
            , "<?php class C { private(set) string $i; }"
            , "<?php class C { public function __construct(public public(set) string $a) {} }"
            , "<?php class C { public function __construct(protected protected(set) string $b) {} }"
            , "<?php class C { public function __construct(private private(set) string $c) {} }"
            , "<?php class C { public function __construct(public protected(set) string $d) {} }"
            , "<?php class C { public function __construct(public private(set) string $e) {} }"
            , "<?php class C { public function __construct(protected private(set) string $f) {} }"
            , "<?php class C { public function __construct(public(set) string $g) {} }"
            , "<?php class C { public function __construct(protected(set) string $h) {} }"
            , "<?php class C { public function __construct(private(set) string $i) {} }"
            ]
      forM_ validCases $ \src ->
        case parseProgram "test.php" src of
          Left err -> assertFailure ("unexpected parse failure for: " ++ show src ++ ": " ++ show (formatParseError err))
          Right _ -> pure ()

  , testCase "Constructor promotion with final modifier (Issue #145)" $ do
      let src = "<?php class C { function __construct(final private int $x, public final int $y, public private(set) final int $z, final readonly int $w) {} }"
      case parseProgram "test.php" src of
        Left err -> assertFailure (show (formatParseError err))
        Right (Program _ stmts) -> case stmts of
          [StmtClass _ cd] -> case classMembers cd of
            [MemberMethod md] -> case methodParams md of
              [p1, p2, p3, p4] -> do
                assertEqual "p1 vis" (Just Private) (paramVis p1)
                assertBool "p1 final" (paramFinal p1)
                assertBool "p1 not readonly" (not (paramReadonly p1))

                assertEqual "p2 vis" (Just Public) (paramVis p2)
                assertBool "p2 final" (paramFinal p2)
                assertBool "p2 not readonly" (not (paramReadonly p2))

                assertEqual "p3 vis" (Just Public) (paramVis p3)
                assertEqual "p3 write vis" (Just Private) (paramWriteVis p3)
                assertBool "p3 final" (paramFinal p3)

                assertEqual "p4 vis" Nothing (paramVis p4)
                assertBool "p4 readonly" (paramReadonly p4)
                assertBool "p4 final" (paramFinal p4)
              _ -> assertFailure "Expected 4 params"
            _ -> assertFailure "Expected MemberMethod"
          _ -> assertFailure "Expected StmtClass"

      -- Reject final on non-promoted parameters
      let rejectNonPromoted =
            [ "<?php class C { function __construct(final int $x) {} }"
            , "<?php function foo(final int $x) {}"
            , "<?php class C { function foo(final int $x) {} }"
            , "<?php function foo(final private int $x) {}"
            , "<?php class C { function __construct(final final private int $x) {} }"
            , "<?php abstract class C { abstract function __construct(final private int $x); }"
            ]
      _ <- forM rejectNonPromoted $ \badSrc ->
        case parseProgram "test.php" badSrc of
          Left _ -> pure ()
          Right _ -> assertFailure ("Expected parse failure for: " ++ show badSrc)

      -- Verify round-trip through pretty printing
      case parseProgram "test.php" src of
        Left err -> assertFailure (show (formatParseError err))
        Right prog -> do
          let printed = prettyPrint prog
          case parseProgram "test.php" printed of
            Left err -> assertFailure ("Reparsing printed output failed: " ++ show (formatParseError err) ++ "\nprinted:\n" ++ show printed)
            Right prog2 ->
              assertEqual "round-trip AST equal" (stripAnnotations prog) (stripAnnotations prog2)

  , testCase "New without parentheses method call: new Service()->process()" $ do
      let src = "new Service()->process()"
      case parseExpression "test.php" src of
        Left err -> assertFailure (show (formatParseError err))
        Right expr -> case expr of
          ExprMethodCall _ (ExprNew _ (ClassTargetName (QualifiedName _ NameUnqualified ["Service"])) []) (MemberIdent (Ident _ "process")) (ArgsList []) ->
            pure ()
          other -> assertFailure ("Expected ExprMethodCall on ExprNew, got: " ++ show other)

  , testCase "New without parentheses class constant fetch: new Config()::KEY" $ do
      let src = "new Config()::KEY"
      case parseExpression "test.php" src of
        Left err -> assertFailure (show (formatParseError err))
        Right expr -> case expr of
          ExprClassConstFetch _ (ClassTargetExpr (ExprNew _ _ [])) (ConstNameIdent (Ident _ "KEY")) ->
            pure ()
          other -> assertFailure ("Expected ExprClassConstFetch on ExprNew, got: " ++ show other)

  , testCase "rejects member dereferencing on unparenthesized new (Issue #130)" $ do
      let assertRejects label src = case parseExpression "test.php" src of
            Left _ -> pure ()
            Right expr -> assertFailure (label ++ " should be a parse error, got: " ++ show expr)
      assertRejects "method call" "new Service->process()"
      assertRejects "chained method call" "new Service->a->b()"
      assertRejects "class constant fetch" "new Service::CONST"
      assertRejects "array dereference" "new Service[$key]"

  , testCase "new without parentheses parses only with call parens or wrapping parens (Issue #130)" $ do
      let assertParses label src = case parseExpression "test.php" src of
            Left err -> assertFailure (label ++ " failed: " ++ show (formatParseError err))
            Right _ -> pure ()
      assertParses "call parens then method" "new Service()->process()"
      assertParses "call parens then constant" "new Config()::KEY"
      assertParses "call parens then array" "new Service()[$key]"
      assertParses "wrapped in parens" "(new Service)->process()"
      assertParses "wrapped in parens, no args anywhere" "(new Service)->prop"

  , testCase "New with arguments method call chain: new Client($host, $port)->connect()->send('ping')" $ do
      let src = "new Client($host, $port)->connect()->send('ping')"
      case parseExpression "test.php" src of
        Left err -> assertFailure (show (formatParseError err))
        Right expr -> case expr of
          ExprMethodCall _ (ExprMethodCall _ (ExprNew _ _ [_, _]) _ _) _ _ ->
            pure ()
          other -> assertFailure ("Expected chained call, got: " ++ show other)

  , testGroup "Property final/abstract modifiers (issue #5)"
    [ testCase "final public property parses" $ do
        let src = "<?php class C { final public string $name = \"test\"; }"
        case parseProgram "test.php" src of
          Left err -> assertFailure (show (formatParseError err))
          Right (Program _ stmts) -> case stmts of
            [StmtClass _ cd] -> case classMembers cd of
              [MemberProperty pd] -> do
                let m = propModifier pd
                assertBool "final modifier set" (propFinal m)
                assertEqual "read vis" (Just Public) (propVis m)
              _ -> assertFailure "Expected MemberProperty"
            _ -> assertFailure "Expected StmtClass"

    , testCase "abstract hooked property in abstract class parses without default" $ do
        let src = "<?php abstract class C { abstract public string $name { get; } }"
        case parseProgram "test.php" src of
          Left err -> assertFailure (show (formatParseError err))
          Right (Program _ stmts) -> case stmts of
            [StmtClass _ cd] -> case classMembers cd of
              [MemberProperty pd] -> do
                let m = propModifier pd
                assertBool "abstract modifier set" (propAbstract m)
                assertEqual "no default value" Nothing
                  (case propItems pd of [(_, v)] -> v; _ -> Just (error "unreachable"))
              _ -> assertFailure "Expected MemberProperty"
            _ -> assertFailure "Expected StmtClass"

    , testCase "hook abstractness must match property abstractness (Issue #349)" $ do
        let rejected =
              [ "<?php class C { public int $x { get; } }"
              , "<?php class C { public int $x { get => 1; set; } }"
              , "<?php abstract class A { public int $x { get; } }"
              , "<?php trait T { public int $x { get; } }"
              , "<?php new class { public int $x { get; } };"
              , "<?php abstract class A { abstract public int $y { get => 1; } }"
              , "<?php abstract class A { abstract public int $z { get => 1; set => $this->raw = $value; } }"
              , "<?php trait T { abstract public int $x { get { return 1; } } }"
              ]
            accepted =
              [ "<?php abstract class A { abstract public int $x { get; } }"
              , "<?php abstract class A { abstract public int $x { get; set => 1; } }"
              , "<?php abstract class A { abstract public int $x { get { return 1; } set; } }"
              , "<?php trait T { abstract public int $x { get; } }"
              , "<?php interface I { public int $x { get; set; } }"
              , "<?php class C { public int $x { get => 1; set { } } }"
              ]
        forM_ rejected $ \src ->
          case parseProgram "test.php" src of
            Left _ -> pure ()
            Right _ -> assertFailure ("expected hook abstractness rejection for: " ++ show src)
        forM_ accepted $ \src ->
          case parseProgram "test.php" src of
            Left err -> assertFailure (show src ++ ": " ++ show (formatParseError err))
            Right _ -> pure ()

    , testCase "abstract properties without hooks are rejected (Issue #348)" $ do
        let rejected =
              [ "<?php abstract class C { abstract public int $x; }"
              , "<?php abstract class C { public abstract string $x; }"
              , "<?php abstract class C { abstract public int $x = 1; }"
              , "<?php abstract class C { abstract public int $x, $y; }"
              , "<?php abstract class C { abstract $x; }"
              ]
        forM_ rejected $ \src ->
          case parseProgram "test.php" src of
            Left _ -> pure ()
            Right _ -> assertFailure ("expected unhooked abstract property rejection for: " ++ show src)

    , testCase "modifier permutations parse to equivalent ASTs" $ do
        let srcs =
              [ "<?php class C { final public string $name; }"
              , "<?php class C { public final string $name; }"
              ]
        mods <- forM srcs $ \src ->
          case parseProgram "test.php" src of
            Left err -> assertFailure (show (formatParseError err))
            Right (Program _ [StmtClass _ cd]) -> case classMembers cd of
              [MemberProperty pd] -> pure (propModifier pd)
              _ -> assertFailure ("Expected MemberProperty in " ++ show src)
            _ -> assertFailure ("Expected one class in " ++ show src)
        case mods of
          [m1, m2] -> assertEqual "permutations equal" m1 m2
          _ -> assertFailure "Expected 2 modifier sets"

    , testCase "final/abstract methods still parse after modifier extension" $ do
        let src = "<?php abstract class C { final public function f() {} public final static function g() {} abstract protected function h(); }"
        case parseProgram "test.php" src of
          Left err -> assertFailure (show (formatParseError err))
          Right (Program _ stmts) -> case stmts of
            [StmtClass _ cd] -> case classMembers cd of
              [MemberMethod m1, MemberMethod m2, MemberMethod m3] -> do
                assertBool "m1 final" (methodFinal (methodModifier m1))
                assertBool "m2 final+static" (methodFinal (methodModifier m2) && methodStatic (methodModifier m2))
                assertBool "m3 abstract" (methodAbstract (methodModifier m3))
              _ -> assertFailure "Expected 3 MemberMethod"
            _ -> assertFailure "Expected StmtClass"

    , testCase "final/abstract survive pretty-print round-trip" $ do
        let src = "<?php abstract class C { final public string $a; abstract protected int $b { get; } }"
        case parseProgram "test.php" src of
          Left err -> assertFailure (show (formatParseError err))
          Right prog -> do
            let printed = prettyPrint prog
            case parseProgram "test.php" printed of
              Left err -> assertFailure ("reparsing printed output failed: " ++ show (formatParseError err) ++ "\nprinted: " ++ show printed)
              Right prog2 ->
                assertEqual "round-trip AST equal" (stripAnnotations prog) (stripAnnotations prog2)
        ]

  , testCase "exit(...) and die(...) first-class callables (Issue #322)" $ do
      let progSrc = "<?php\n$f = exit(...);\n$g = die(...);\n"
      case parseProgram "test.php" progSrc of
        Left err -> assertFailure (show (formatParseError err))
        Right prog -> do
          let printed = prettyPrint prog
          case parseProgram "test.php" printed of
            Left err -> assertFailure ("reparsing printed output failed: " ++ show (formatParseError err) ++ "\nprinted: " ++ show printed)
            Right prog2 ->
              assertEqual "round-trip AST equal" (stripAnnotations prog) (stripAnnotations prog2)

      forM_ ["exit(...)", "die(...)"] $ \exprSrc ->
        case parseExpression "test.php" exprSrc of
          Left err -> assertFailure (T.unpack exprSrc ++ " failed: " ++ show (formatParseError err))
          Right expr -> do
            let printed = prettyPrintExpr expr
            assertEqual "printed matches source" exprSrc printed
            case parseExpression "test.php" printed of
              Left err -> assertFailure ("reparsing printed " ++ show printed ++ " failed: " ++ show (formatParseError err))
              Right expr2 ->
                assertEqual "round-trip AST equal" (stripAnnotations expr) (stripAnnotations expr2)

  , testCase "Reject private and protected interface property hooks (Issue #434)" $ do
      let rejected =
            [ "<?php interface I { private int $x { get; } }"
            , "<?php interface I { protected int $x { get; } }"
            , "<?php interface I { private int $x { get; set; } }"
            , "<?php interface I { protected private(set) int $x { get; set; } }"
            ]
          accepted =
            [ "<?php interface I { public int $x { get; } }"
            , "<?php interface I { var int $x { get; } }"
            , "<?php interface I { public private(set) int $x { get; set; } }"
            , "<?php interface I { private(set) int $x { get; set; } }"
            ]
      forM_ rejected $ \src ->
        case parseProgram "test.php" src of
          Left _ -> pure ()
          Right _ -> assertFailure ("expected rejection for: " ++ show src)
      forM_ accepted $ \src ->
        case parseProgram "test.php" src of
          Left err -> assertFailure ("unexpected parse failure for: " ++ show src ++ ": " ++ show (formatParseError err))
          Right _ -> pure ()

  , testCase "Reject default values on virtual hooked properties (Issue #470)" $ do
      let rejected =
            [ "<?php class C { public int $x = 1 { get => 2; } }"
            , "<?php class C { public int $x = 1 { get { return 2; } } }"
            , "<?php class C { public int $x = 1 { set { } } }"
            , "<?php class C { public int $y = 0; public int $x = 1 { get => $this->y; } }"
            , "<?php class C { public function x(): int { return 1; } public int $x = 1 { get => $this->x(); } }"
            , "<?php class C { public int $x = 1 { get { $f = function() { return $this->x; }; return $f(); } } }"
            , "<?php class C { public int $x = 1 { get { $f = fn() => $this->x; return $f(); } } }"
            , "<?php class C { public int $x = 1 { get { function f() { return $this->x; } return 1; } } }"
            , "<?php class C { public int $x = 1 { get => $this->X; } }"
            , "<?php class C { public int $x = 1 { get => $this->{'y'}; } }"
            , "<?php abstract class C { abstract public int $x = 1 { get; } }"
            , "<?php interface I { public int $x = 1 { get; } }"
            , "<?php trait T { public int $x = 1 { get => 2; } }"
            , "<?php $o = new class { public int $x = 1 { get => 2; } };"
            ]
          accepted =
            [ "<?php class C { public int $x = 1; }"
            , "<?php class C { public int $x { get => 2; } }"
            , "<?php class C { public int $x = 1 { get => $this->x; } }"
            , "<?php class C { public int $x = 1 { get { return $this->x; } } }"
            , "<?php class C { public int $x = 1 { set => $value + 1; } }"
            , "<?php class C { public int $x = 1 { get => 2; set { $this->x = $value; } } }"
            , "<?php class C { public int $x = 1 { get => $this?->x ?? 0; } }"
            , "<?php class C { public string $x = 'a' { get => \"$this->x\"; } }"
            , "<?php class C { public int $x = 1 { get => $this->{'x'}; } }"
            , "<?php class C { public int $x = 1 { get => ($this)->x; } }"
            , "<?php class C { public int $x1 = 1 { get => $this->{'x' . 1}; } }"
            , "<?php class C { public int $x = 1 { get { $a = new class($this->x) { function __construct($x) {} }; return 1; } } }"
            , "<?php abstract class C { abstract public int $x = 1 { get => $this->x; set; } }"
            , "<?php class C { public function __construct(public int $x = 1 { get => 2; }) {} }"
            ]
      forM_ rejected $ \src ->
        case parseProgram "test.php" src of
          Left _ -> pure ()
          Right _ -> assertFailure ("expected rejection for: " ++ show src)
      forM_ accepted $ \src ->
        case parseProgram "test.php" src of
          Left err -> assertFailure ("unexpected parse failure for: " ++ show src ++ ": " ++ show (formatParseError err))
          Right _ -> pure ()

  , testCase "Reject bare or whitespace-separated (set) asymmetric visibility (Issue #471)" $ do
      let rejected =
            [ "<?php class C { public function __construct(public (set) int $x) {} }"
            , "<?php class C { public (set) int $x; }"
            , "<?php class C { public /*c*/ (set) int $x; }"
            , "<?php class C { public( set ) int $x; }"
            , "<?php class C { private( set) int $x; }"
            , "<?php class C { private(set ) int $x; }"
            , "<?php class C { (set) int $x; }"
            ]
          accepted =
            [ "<?php class C { public private(set) int $x; }"
            , "<?php class C { public protected(set) int $x; }"
            , "<?php class C { public(SET) int $x; }"
            , "<?php class C { PUBLIC(set) int $x; }"
            , "<?php class C { public(set)int $x; }"
            , "<?php class C { public function __construct(public private(set) int $x) {} }"
            ]
      forM_ rejected $ \src ->
        case parseProgram "test.php" src of
          Left _ -> pure ()
          Right _ -> assertFailure ("expected rejection for: " ++ show src)
      forM_ accepted $ \src ->
        case parseProgram "test.php" src of
          Left err -> assertFailure ("unexpected parse failure for: " ++ show src ++ ": " ++ show (formatParseError err))
          Right _ -> pure ()

  , testCase "Reject incompatible set hook parameters and asymmetric visibility on virtual hooks (Issue #474)" $ do
      let rejected =
            [ "<?php class C { public int $x { set($v) => $v; } }"
            , "<?php class C { public int $x { set(string $v) => 1; } }"
            , "<?php class C { public int $x { set(float $v) => 1; } }"
            , "<?php class C { public $x { set(int $v) => $v; } }"
            , "<?php class C { public $x { set(mixed $v) => $v; } }"
            , "<?php class C { public mixed $x { set($v) => $v; } }"
            , "<?php class C { public mixed $x { set(int $v) => $v; } }"
            , "<?php class C { public ?int $x { set(int $v) => 1; } }"
            , "<?php class C { public int|string $x { set(int $v) => 1; } }"
            , "<?php class C { public object $x { set(Foo $v) => $v; } }"
            , "<?php class C { public Foo $x { set(int $v) => $v; } }"
            , "<?php class C { public iterable $x { set(array $v) => []; } }"
            , "<?php class C { public iterable $x { set(array|callable $v) => []; } }"
            , "<?php class C { public function __construct(public int $x { set(string $v) => 1; }) {} }"
            , "<?php abstract class C { abstract public int $x { set(string $v); } }"
            , "<?php interface I { public int $x { set(string $v); } }"
            , "<?php class C { public private(set) int $x { get => 1; } }"
            , "<?php class C { public protected(set) int $x { get => 1; } }"
            , "<?php class C { private(set) int $x { get => 1; } }"
            , "<?php class C { public private(set) int $x { set { } } }"
            , "<?php class C { public function __construct(public private(set) int $x { get => 1; }) {} }"
            , "<?php interface I { public private(set) int $x { get; } }"
            , "<?php abstract class C { abstract public private(set) int $x { get; } }"
            ]
          accepted =
            [ "<?php class C { public int $x { set(int $v) => $v; } }"
            , "<?php class C { public int $x { set(int|string $v) => 1; } }"
            , "<?php class C { public int $x { set(?int $v) => 1; } }"
            , "<?php class C { public int $x { set(mixed $v) => 1; } }"
            , "<?php class C { public $x { set($v) => $v; } }"
            , "<?php class C { public mixed $x { set(mixed $v) => $v; } }"
            , "<?php class C { public true $x { set(bool $v) => true; } }"
            , "<?php class C { public array $x { set(iterable $v) => []; } }"
            , "<?php class C { public iterable $x { set(array|Traversable $v) => []; } }"
            , "<?php class C { public iterable $x { set(array|\\Traversable $v) => []; } }"
            , "<?php class C { public Foo $x { set(Bar $v) => $v; } }"
            , "<?php class C { public Foo $x { set(object $v) => $v; } }"
            , "<?php class C { public Foo $x { set(callable $v) => $v; } }"
            , "<?php class C { public int $x { get => 1; } }"
            , "<?php class C { public public(set) int $x { get => 1; } }"
            , "<?php class C { public(set) int $x { get => 1; } }"
            , "<?php class C { public private(set) int $x { get => $this->x; } }"
            , "<?php class C { public private(set) int $x { get => 1; set { } } }"
            , "<?php class C { public private(set) int $x { set => $value; } }"
            ]
      forM_ rejected $ \src ->
        case parseProgram "test.php" src of
          Left _ -> pure ()
          Right _ -> assertFailure ("expected rejection for: " ++ show src)
      forM_ accepted $ \src ->
        case parseProgram "test.php" src of
          Left err -> assertFailure ("unexpected parse failure for: " ++ show src ++ ": " ++ show (formatParseError err))
          Right _ -> pure ()
  ]
