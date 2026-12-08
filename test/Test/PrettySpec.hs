{-# LANGUAGE OverloadedStrings #-}

module Test.PrettySpec (prettyTests) where

import Test.Tasty
import Test.Tasty.HUnit
import qualified Data.Text as T
import Control.Monad (forM_)
import Language.PHP

prettyTests :: TestTree
prettyTests = testGroup "Pretty Printer Specifications"
  [ testCase "Pretty print simple class with property and method" $ do
      let src = "<?php\n\nclass Greeter {\n    public string $greeting = \"Hello\";\n    public function greet(string $name): string {\n        return ($this->greeting . $name);\n    }\n}"
      case parseProgram "test.php" src of
        Left err -> assertFailure (show (formatParseError err))
        Right ast -> do
          let printed = prettyPrint ast
          assertBool "Printed contains class Greeter" ("class Greeter" `T.isInfixOf` printed)
          assertBool "Printed contains function greet" ("function greet" `T.isInfixOf` printed)

  , testGroup "Non-trailing omitted-slot controls stay unchanged (Issue #399)"
      [ testCase (T.unpack src) $ case parseProgram "issue-399.php" src of
          Left err -> assertFailure (show (formatParseError err))
          Right ast -> assertEqual "unchanged output" expected (prettyPrint ast)
      | (src, expected) <-
          [ ("<?php [$a, $b] = $p;", "<?php\n\n[$a, $b] = $p;")
          , ("<?php [$a, , $b] = $p;", "<?php\n\n[$a, , $b] = $p;")
          , ("<?php [1, 2];", "<?php\n\n[1, 2];")
          , ("<?php list($a, $b) = $p;", "<?php\n\nlist($a, $b) = $p;")
          , ("<?php [];", "<?php\n\n[];")
          ]
      ]

  , testCase "prettyPrint keeps parentheses around new before a method call (Issue #308)" $ do
      case parseProgram "issue-308.php" "<?php (new C())->f();" of
        Left err -> assertFailure (show (formatParseError err))
        Right ast ->
          assertEqual "Keeps syntax accepted by PHP 8.2 and 8.3"
            "<?php\n\n(new C())->f();"
            (prettyPrint ast)

  , testCase "prettyPrint keeps parentheses around anonymous class instantiation before member access (Issue #324)" $ do
      let src = "<?php (new class { public function m() {} })->m(); $p = (new class { public $x; })->x; $q = (new class {})?->m(); $r = (new class {})[0];"
      case parseProgram "issue-324.php" src of
        Left err -> assertFailure (show (formatParseError err))
        Right ast -> do
          let printed = prettyPrint ast
          assertEqual "Keeps parentheses around anonymous class before member access"
            "<?php\n\n(new class() {\n    public function m() {\n        \n    }\n})->m();\n$p = (new class() {\n    public $x;\n})->x;\n$q = (new class() {\n    \n})?->m();\n$r = (new class() {\n    \n})[0];"
            printed
          case parseProgram "reparsed.php" printed of
            Left err -> assertFailure (show (formatParseError err))
            Right reparsed ->
              assertEqual "Round-trips" (stripAnnotations ast) (stripAnnotations reparsed)

  , testCase "prettyPrint keeps parentheses around a closure before a call or member access (Issue #323)" $ do
      let src = "<?php (function () {})(); $f = (function () {})(...); (function () {})->bindTo($obj); (static function () {})[0];"
      case parseProgram "issue-323.php" src of
        Left err -> assertFailure (show (formatParseError err))
        Right ast -> do
          let printed = prettyPrint ast
          assertEqual "Keeps the closure callee and dereference base parenthesized"
            "<?php\n\n(function () {\n    \n})();\n$f = (function () {\n    \n})(...);\n(function () {\n    \n})->bindTo($obj);\n(static function () {\n    \n})[0];"
            printed
          case parseProgram "reparsed.php" printed of
            Left err -> assertFailure (show (formatParseError err))
            Right reparsed ->
              assertEqual "Round-trips" (stripAnnotations ast) (stripAnnotations reparsed)

  , testCase "prettyPrint keeps parentheses around a match before a call or member access (Issue #345)" $ do
      let src = "<?php $a = (match ($x) { 1 => new C() })->method(); $p = (match ($x) { 1 => $o })->prop; $n = (match ($x) { 1 => $o })?->prop; $b = (match ($x) { 1 => $fn })(); $c = (match ($x) { 1 => $fn })(...); $d = (match ($x) { 1 => [1, 2] })[0]; $e = (match ($x) { 1 => 'C' })::X;"
      case parseProgram "issue-345.php" src of
        Left err -> assertFailure (show (formatParseError err))
        Right ast -> do
          let printed = prettyPrint ast
          assertEqual "Keeps the match callee and dereference base parenthesized"
            "<?php\n\n$a = (match ($x) {\n    1 => new C()\n})->method();\n$p = (match ($x) {\n    1 => $o\n})->prop;\n$n = (match ($x) {\n    1 => $o\n})?->prop;\n$b = (match ($x) {\n    1 => $fn\n})();\n$c = (match ($x) {\n    1 => $fn\n})(...);\n$d = (match ($x) {\n    1 => [1, 2]\n})[0];\n$e = (match ($x) {\n    1 => 'C'\n})::X;"
            printed
          case parseProgram "reparsed.php" printed of
            Left err -> assertFailure (show (formatParseError err))
            Right reparsed ->
              assertEqual "Round-trips" (stripAnnotations ast) (stripAnnotations reparsed)

  , testCase "Pretty print anonymous class attributes after new (Issue #46)" $ do
      let attrs = [AttributeGroup () [Attribute () (QualifiedName () NameUnqualified ["Attribute"]) []]]
          expr = ExprNewAnonClass () attrs (ClassModifier False False False) [] Nothing [] []
          printed = prettyPrintExpr expr
      assertBool "Attributes follow new" ("new #[Attribute]" `T.isInfixOf` printed)
      case parseExpression "anon.php" printed of
        Left err -> assertFailure (show (formatParseError err))
        Right reparsed ->
          assertEqual "Pretty output round-trips" expr (stripAnnotations reparsed)

  , testCase "Pretty print PHP 8.4 property hooks" $ do
      let src = "<?php\n\nclass User {\n    public string $name {\n        get => $this->name;\n        set(string $val) {\n            $this->name = $val;\n        }\n    }\n}"
      case parseProgram "test.php" src of
        Left err -> assertFailure (show (formatParseError err))
        Right ast -> do
          let printed = prettyPrint ast
          assertBool "Printed contains get =>" ("get =>" `T.isInfixOf` printed)
          assertBool "Printed contains set(" ("set(" `T.isInfixOf` printed)

  , testCase "Pretty print PHP 8.4 asymmetric visibility" $ do
      let src = "<?php\n\nclass Status {\n    public private(set) string $title;\n}"
      case parseProgram "test.php" src of
        Left err -> assertFailure (show (formatParseError err))
        Right ast -> do
          let printed = prettyPrint ast
          assertBool "Printed contains private(set)" ("private(set)" `T.isInfixOf` printed)

  , testCase "Pretty print PHP 8.5 pipe operator" $ do
      let exprSrc = "(($x |> 'trim') |> 'strtolower')"
      case parseExpression "test.php" exprSrc of
        Left err -> assertFailure (show (formatParseError err))
        Right ast -> do
          let printed = prettyPrintExpr ast
          assertBool "Printed contains |>" ("|>" `T.isInfixOf` printed)

  , testCase "Pretty print interpolated string with escaped double quotes (Issue #111)" $ do
      case parseExpression "test.php" "\"hello \\\"world\\\" $x\"" of
        Left err -> assertFailure (show (formatParseError err))
        Right ast -> do
          let printed = prettyPrintExpr ast
          assertEqual "Escapes double quotes in output" "\"hello \\\"world\\\" {$x}\"" printed

  , testCase "prettyPrintExpr on ExprCall with property fetch parenthesizes callee" $ do
      let expr = ExprCall () (ExprPropertyFetch () (ExprVar () (SimpleVar () (VarName () "obj"))) (MemberIdent (Ident () "prop"))) (ArgsList [])
      let printed = prettyPrintExpr expr
      assertEqual "Prints with parens around property fetch" "($obj->prop)()" printed
      case parseExpression "test.php" printed of
        Left err -> assertFailure (show (formatParseError err))
        Right reparsed -> do
          let reparsedStripped = stripAnnotations reparsed
          assertEqual "Round-trips back to ExprCall rather than ExprMethodCall" expr reparsedStripped

  , testCase "prettyPrintExpr on ExprCall with nullsafe property fetch parenthesizes callee" $ do
      let expr = ExprCall () (ExprNullsafePropertyFetch () (ExprVar () (SimpleVar () (VarName () "obj"))) (MemberIdent (Ident () "prop"))) (ArgsList [])
      let printed = prettyPrintExpr expr
      assertEqual "Prints with parens around nullsafe property fetch" "($obj?->prop)()" printed
      case parseExpression "test.php" printed of
        Left err -> assertFailure (show (formatParseError err))
        Right reparsed -> do
          let reparsedStripped = stripAnnotations reparsed
          assertEqual "Round-trips back to ExprCall rather than ExprNullsafeMethodCall" expr reparsedStripped

  , testCase "prettyPrintExpr on ExprCall with static property fetch parenthesizes callee" $ do
      let expr = ExprCall () (ExprStaticPropertyFetch () (ClassTargetName (QualifiedName () NameUnqualified ["Foo"])) (VarName () "prop")) (ArgsList [])
      let printed = prettyPrintExpr expr
      assertEqual "Prints with parens around static property fetch" "(Foo::$prop)()" printed
      case parseExpression "test.php" printed of
        Left err -> assertFailure (show (formatParseError err))
        Right reparsed -> do
          let reparsedStripped = stripAnnotations reparsed
          assertEqual "Round-trips back to ExprCall rather than static method call" expr reparsedStripped

  , testCase "prettyPrintExpr on ExprCall with class const fetch parenthesizes callee" $ do
      let expr = ExprCall () (ExprClassConstFetch () (ClassTargetName (QualifiedName () NameUnqualified ["Foo"])) (ConstNameIdent (Ident () "CONST"))) (ArgsList [])
      let printed = prettyPrintExpr expr
      assertEqual "Prints with parens around class const fetch" "(Foo::CONST)()" printed
      case parseExpression "test.php" printed of
        Left err -> assertFailure (show (formatParseError err))
        Right reparsed -> do
          let reparsedStripped = stripAnnotations reparsed
          assertEqual "Round-trips back to ExprCall rather than ExprStaticCall" expr reparsedStripped

  , testCase "prettyPrintExpr on ExprAssign operand in ExprBinary parenthesizes the assignment (Issue #12)" $ do
      let assign = ExprAssign () Nothing (ExprVar () (SimpleVar () (VarName () "y"))) (ExprLit () (LitInt () 1 "1"))
      let expr = ExprBinary () OpAdd assign (ExprLit () (LitInt () 2 "2"))
      let printed = prettyPrintExpr expr
      assertEqual "Prints with parens around the assignment" "(($y = 1) + 2)" printed
      case parseExpression "test.php" printed of
        Left err -> assertFailure (show (formatParseError err))
        Right reparsed ->
          assertEqual "Round-trips preserving precedence" expr (stripAnnotations reparsed)

  , testCase "prettyPrintExpr on ExprAssign operand in ExprTernary condition parenthesizes the assignment (Issue #12)" $ do
      let assign = ExprAssign () Nothing (ExprVar () (SimpleVar () (VarName () "x"))) (ExprConstFetch () (QualifiedName () NameUnqualified ["foo"]))
      let expr = ExprTernary () assign (Just (ExprLit () (LitInt () 1 "1"))) (ExprLit () (LitInt () 2 "2"))
      let printed = prettyPrintExpr expr
      assertEqual "Prints with parens around the assignment" "(($x = foo) ? 1 : 2)" printed
      case parseExpression "test.php" printed of
        Left err -> assertFailure (show (formatParseError err))
        Right reparsed ->
          assertEqual "Round-trips preserving precedence" expr (stripAnnotations reparsed)

  , testCase "prettyPrintExpr on top-level ExprAssign prints without extraneous outer parentheses (Issue #12)" $ do
      let expr = ExprAssign () Nothing (ExprVar () (SimpleVar () (VarName () "x")))
                   (ExprBinary () OpAdd (ExprLit () (LitInt () 1 "1")) (ExprLit () (LitInt () 2 "2")))
      assertEqual "Top-level assignment has no outer parens" "$x = (1 + 2)" (prettyPrintExpr expr)
      assertEqual "Statement-level assignment has no outer parens" "$x = (1 + 2);"
        (prettyPrintStmt (StmtExpr () expr))

  , testCase "prettyPrintExpr preserves unparenthesized chained property and array accesses" $ do
      let chainProp = ExprPropertyFetch () (ExprPropertyFetch () (ExprVar () (SimpleVar () (VarName () "obj"))) (MemberIdent (Ident () "a"))) (MemberIdent (Ident () "b"))
      assertEqual "Property chain has no parens" "$obj->a->b" (prettyPrintExpr chainProp)
      let methodOnProp = ExprMethodCall () (ExprPropertyFetch () (ExprVar () (SimpleVar () (VarName () "obj"))) (MemberIdent (Ident () "a"))) (MemberIdent (Ident () "foo")) (ArgsList [])
      assertEqual "Method call on property has no parens" "$obj->a->foo()" (prettyPrintExpr methodOnProp)
      let arrayOnProp = ExprArrayAccess () (ExprPropertyFetch () (ExprVar () (SimpleVar () (VarName () "obj"))) (MemberIdent (Ident () "a"))) (Just (ExprLit () (LitInt () 0 "0")))
      assertEqual "Array access on property has no parens" "$obj->a[0]" (prettyPrintExpr arrayOnProp)

  , testCase "prettyQualifiedName on NameRelative does not duplicate namespace prefix (Issue #18)" $ do
      case parseExpression "test.php" "namespace\\Foo" of
        Left err -> assertFailure (show (formatParseError err))
        Right ast -> do
          let printed = prettyPrintExpr ast
          assertEqual "Prints a single namespace prefix" "namespace\\Foo" printed
          case parseExpression "test.php" printed of
            Left err2 -> assertFailure (show (formatParseError err2))
            Right reparsed ->
              assertEqual "Round-trips" (stripAnnotations ast) (stripAnnotations reparsed)

  , testCase "prettyQualifiedName on nested NameRelative does not duplicate namespace prefix (Issue #18)" $ do
      case parseExpression "test.php" "namespace\\Foo\\Bar" of
        Left err -> assertFailure (show (formatParseError err))
        Right ast -> do
          let printed = prettyPrintExpr ast
          assertEqual "Prints a single namespace prefix" "namespace\\Foo\\Bar" printed
          case parseExpression "test.php" printed of
            Left err2 -> assertFailure (show (formatParseError err2))
            Right reparsed ->
              assertEqual "Round-trips" (stripAnnotations ast) (stripAnnotations reparsed)

  , testCase "prettyQualifiedName on NameRelative whose first identifier is namespace (Issue #18)" $ do
      case parseExpression "test.php" "namespace\\namespace" of
        Left err -> assertFailure (show (formatParseError err))
        Right ast -> do
          let printed = prettyPrintExpr ast
          assertEqual "Prints prefix plus identifier namespace" "namespace\\namespace" printed
          case parseExpression "test.php" printed of
            Left err2 -> assertFailure (show (formatParseError err2))
            Right reparsed ->
              assertEqual "Round-trips" (stripAnnotations ast) (stripAnnotations reparsed)

  , testCase "prettyQualifiedName on constructed NameRelative without namespace in parts (Issue #18)" $ do
      let expr = ExprConstFetch () (QualifiedName () NameRelative ["Foo"])
      assertEqual "Prints a single namespace prefix" "namespace\\Foo" (prettyPrintExpr expr)
      case parseExpression "test.php" (prettyPrintExpr expr) of
        Left err -> assertFailure (show (formatParseError err))
        Right reparsed ->
          assertEqual "Round-trips" expr (stripAnnotations reparsed)

  , testCase "prettyQualifiedName on NameUnqualified is unaffected (Issue #18)" $ do
      case parseExpression "test.php" "Foo" of
        Left err -> assertFailure (show (formatParseError err))
        Right ast -> do
          let printed = prettyPrintExpr ast
          assertEqual "Unqualified name is unchanged" "Foo" printed
          case parseExpression "test.php" printed of
            Left err2 -> assertFailure (show (formatParseError err2))
            Right reparsed ->
              assertEqual "Round-trips" (stripAnnotations ast) (stripAnnotations reparsed)

  , testCase "prettyQualifiedName on NameFullyQualified is unaffected (Issue #18)" $ do
      case parseExpression "test.php" "\\Foo\\Bar" of
        Left err -> assertFailure (show (formatParseError err))
        Right ast -> do
          let printed = prettyPrintExpr ast
          assertEqual "Fully-qualified name is unchanged" "\\Foo\\Bar" printed
          case parseExpression "test.php" printed of
            Left err2 -> assertFailure (show (formatParseError err2))
            Right reparsed ->
              assertEqual "Round-trips" (stripAnnotations ast) (stripAnnotations reparsed)

  , testCase "prettyPrintExpr on ExprYield property fetch parenthesizes the yield (Issue #22)" $ do
      let expr = ExprPropertyFetch () (ExprYield () Nothing (Just (ExprVar () (SimpleVar () (VarName () "x"))))) (MemberIdent (Ident () "prop"))
      let printed = prettyPrintExpr expr
      assertEqual "Prints with parens around yield" "(yield $x)->prop" printed
      case parseExpression "test.php" printed of
        Left err -> assertFailure (show (formatParseError err))
        Right reparsed ->
          assertEqual "Round-trips preserving postfix structure" expr (stripAnnotations reparsed)

  , testCase "prettyPrintExpr on ExprArrowFunction call parenthesizes the callee (Issue #22)" $ do
      let expr = ExprCall () (ExprArrowFunction () [] False False [] Nothing (ExprVar () (SimpleVar () (VarName () "x")))) (ArgsList [])
      let printed = prettyPrintExpr expr
      assertEqual "Prints with parens around arrow function" "(fn () => $x)()" printed
      case parseExpression "test.php" printed of
        Left err -> assertFailure (show (formatParseError err))
        Right reparsed ->
          assertEqual "Round-trips preserving call structure" expr (stripAnnotations reparsed)

  , testCase "prettyPrintExpr on ExprThrow property fetch parenthesizes the throw (Issue #22)" $ do
      let expr = ExprPropertyFetch () (ExprThrow () (ExprVar () (SimpleVar () (VarName () "e")))) (MemberIdent (Ident () "prop"))
      let printed = prettyPrintExpr expr
      assertEqual "Prints with parens around throw" "(throw $e)->prop" printed
      case parseExpression "test.php" printed of
        Left err -> assertFailure (show (formatParseError err))
        Right reparsed ->
          assertEqual "Round-trips preserving postfix structure" expr (stripAnnotations reparsed)

  , testCase "prettyPrintExpr on ExprYield array access parenthesizes the yield (Issue #22)" $ do
      let expr = ExprArrayAccess () (ExprYield () Nothing (Just (ExprVar () (SimpleVar () (VarName () "x"))))) (Just (ExprLit () (LitInt () 0 "0")))
      let printed = prettyPrintExpr expr
      assertEqual "Prints with parens around yield" "(yield $x)[0]" printed
      case parseExpression "test.php" printed of
        Left err -> assertFailure (show (formatParseError err))
        Right reparsed ->
          assertEqual "Round-trips preserving array access structure" expr (stripAnnotations reparsed)

  , testCase "prettyPrintExpr on ExprYieldFrom property fetch parenthesizes the yield from (Issue #22)" $ do
      let expr = ExprPropertyFetch () (ExprYieldFrom () (ExprVar () (SimpleVar () (VarName () "x")))) (MemberIdent (Ident () "prop"))
      let printed = prettyPrintExpr expr
      assertEqual "Prints with parens around yield from" "(yield from $x)->prop" printed
      case parseExpression "test.php" printed of
        Left err -> assertFailure (show (formatParseError err))
        Right reparsed ->
          assertEqual "Round-trips preserving postfix structure" expr (stripAnnotations reparsed)

  , testCase "prettyPrintExpr on top-level yield, arrow function, and throw prints without extraneous outer parentheses (Issue #22)" $ do
      assertEqual "Top-level yield has no outer parens" "yield $x"
        (prettyPrintExpr (ExprYield () Nothing (Just (ExprVar () (SimpleVar () (VarName () "x"))))))
      assertEqual "Top-level arrow function has no outer parens" "fn () => $x"
        (prettyPrintExpr (ExprArrowFunction () [] False False [] Nothing (ExprVar () (SimpleVar () (VarName () "x")))))
      assertEqual "Top-level throw has no outer parens" "throw $e"
        (prettyPrintExpr (ExprThrow () (ExprVar () (SimpleVar () (VarName () "e")))))

  , testCase "prettyPrintExpr on post-increment of cast parenthesizes the cast (Issue #23)" $ do
      let expr = ExprUnary () OpPostInc
                   (ExprCast () CastInt (ExprVar () (SimpleVar () (VarName () "x"))))
      let printed = prettyPrintExpr expr
      assertEqual "Prints with parens around the cast" "((int)$x)++" printed
      -- PHP rejects incrementing a temporary, so the output is not reparsed (Issue #326).

  , testCase "prettyPrintExpr on post-decrement of cast parenthesizes the cast (Issue #23)" $ do
      let expr = ExprUnary () OpPostDec
                   (ExprCast () CastString (ExprVar () (SimpleVar () (VarName () "s"))))
      let printed = prettyPrintExpr expr
      assertEqual "Prints with parens around the cast" "((string)$s)--" printed
      -- PHP rejects incrementing a temporary, so the output is not reparsed (Issue #326).

  , testCase "prettyPrintExpr on postfix increment of prefix constructs parenthesizes the operand (Issue #23)" $ do
      let varX = ExprVar () (SimpleVar () (VarName () "x"))
      assertEqual "Post-increment of clone has parens" "(clone $x)++"
        (prettyPrintExpr (ExprUnary () OpPostInc (ExprClone () varX Nothing)))
      assertEqual "Post-increment of pre-increment has parens" "(++$x)++"
        (prettyPrintExpr (ExprUnary () OpPostInc (ExprUnary () OpPreInc varX)))
      assertEqual "Post-increment of throw has parens" "(throw $e)++"
        (prettyPrintExpr (ExprUnary () OpPostInc
          (ExprThrow () (ExprVar () (SimpleVar () (VarName () "e"))))))

  , testCase "prettyPrintExpr on plain variable post-increment stays unparenthesized (Issue #23)" $ do
      let varX = ExprVar () (SimpleVar () (VarName () "x"))
      assertEqual "Variable post-increment has no parens" "$x++"
        (prettyPrintExpr (ExprUnary () OpPostInc varX))
      assertEqual "Pre-increment of cast has no parens" "++(int)$x"
        (prettyPrintExpr (ExprUnary () OpPreInc (ExprCast () CastInt varX)))

  , testCase "prettyPrintExpr on post-increment of include parenthesizes the include (Issue #67)" $ do
      let expr = ExprUnary () OpPostInc
                   (ExprInclude () IncInclude (ExprLit () (LitString () "f.php" "'f.php'")))
      let printed = prettyPrintExpr expr
      assertEqual "Prints with parens around the include" "(include 'f.php')++" printed
      -- PHP rejects incrementing a temporary, so the output is not reparsed (Issue #326).

  , testCase "prettyPrintExpr on postfix operators of include constructs parenthesizes the operand (Issue #67)" $ do
      let lit = ExprLit () (LitString () "f.php" "'f.php'")
          inc t = ExprInclude () t lit
          prop = MemberIdent (Ident () "prop")
          idx = Just (ExprLit () (LitInt () 0 "0"))
      assertEqual "Post-increment of include has parens" "(include 'f.php')++"
        (prettyPrintExpr (ExprUnary () OpPostInc (inc IncInclude)))
      assertEqual "Post-decrement of include has parens" "(include 'f.php')--"
        (prettyPrintExpr (ExprUnary () OpPostDec (inc IncInclude)))
      assertEqual "Post-increment of include_once has parens" "(include_once 'f.php')++"
        (prettyPrintExpr (ExprUnary () OpPostInc (inc IncIncludeOnce)))
      assertEqual "Post-increment of require has parens" "(require 'f.php')++"
        (prettyPrintExpr (ExprUnary () OpPostInc (inc IncRequire)))
      assertEqual "Post-increment of require_once has parens" "(require_once 'f.php')++"
        (prettyPrintExpr (ExprUnary () OpPostInc (inc IncRequireOnce)))
      assertEqual "Property fetch on include has parens" "(include 'f.php')->prop"
        (prettyPrintExpr (ExprPropertyFetch () (inc IncInclude) prop))
      assertEqual "Array access on include has parens" "(include 'f.php')[0]"
        (prettyPrintExpr (ExprArrayAccess () (inc IncInclude) idx))
      assertEqual "Call on include has parens" "(include 'f.php')()"
        (prettyPrintExpr (ExprCall () (inc IncInclude) (ArgsList [])))

  , testCase "prettyPrintExpr on top-level include prints without extraneous outer parentheses (Issue #67)" $ do
      let lit = ExprLit () (LitString () "f.php" "'f.php'")
      assertEqual "Top-level include has no outer parens" "include 'f.php'"
        (prettyPrintExpr (ExprInclude () IncInclude lit))

  , testCase "prettyPrintExpr preserves print precedence and postfix contexts (Issue #123)" $ do
      let varX = ExprVar () (SimpleVar () (VarName () "x"))
          litOne = ExprLit () (LitInt () 1 "1")
          printX = ExprPrint () varX
          contexts =
            [ ("top-level print", printX, "print $x")
            , ("binary operand", ExprBinary () OpAdd printX litOne, "((print $x) + 1)")
            , ("property fetch", ExprPropertyFetch () printX (MemberIdent (Ident () "prop")), "(print $x)->prop")
            , ("call", ExprCall () printX (ArgsList []), "(print $x)()")
            ]
      mapM_ (\(name, expr, expected) -> do
        let printed = prettyPrintExpr expr
        assertEqual name expected printed
        case parseExpression "test.php" printed of
          Left err -> assertFailure (name ++ ": " ++ show (formatParseError err))
          Right reparsed ->
            assertEqual (name ++ " round-trip") (stripAnnotations expr) (stripAnnotations reparsed)
        ) contexts

  , testCase "prettyPrintExpr renders exit and die in nested contexts (Issue #124)" $ do
      let varX = ExprVar () (SimpleVar () (VarName () "x"))
          litOne = ExprLit () (LitInt () 1 "1")
          bareExit = ExprExit () ExitExit Nothing
          dieStatus = ExprExit () ExitDie (Just varX)
          contexts =
            [ ("bare exit", bareExit, "exit")
            , ("bare die", ExprExit () ExitDie Nothing, "die")
            , ("exit with status", ExprExit () ExitExit (Just litOne), "exit(1)")
            , ("die with status", dieStatus, "die($x)")
            , ("binary operand", ExprBinary () OpLogicalOr varX dieStatus, "($x or die($x))")
            , ("assignment operand", ExprAssign () Nothing varX bareExit, "$x = exit")
            , ("call base", ExprCall () bareExit (ArgsList []), "(exit)()")
            , ("first-class callable exit", ExprCall () bareExit FirstClassCallable, "exit(...)")
            , ("first-class callable die", ExprCall () (ExprExit () ExitDie Nothing) FirstClassCallable, "die(...)")
            ]
      mapM_ (\(name, expr, expected) -> do
        let printed = prettyPrintExpr expr
        assertEqual name expected printed
        case parseExpression "test.php" printed of
          Left err -> assertFailure (name ++ ": " ++ show (formatParseError err))
          Right reparsed ->
            assertEqual (name ++ " round-trip") (stripAnnotations expr) (stripAnnotations reparsed)
        ) contexts

  , testCase "prettyPrintExpr on operator operands parenthesizes yield, yield from, arrow function, throw, and include (Issue #112)" $ do
      let varX = ExprVar () (SimpleVar () (VarName () "x"))
          litOne = ExprLit () (LitInt () 1 "1")
          litTwo = ExprLit () (LitInt () 2 "2")
          yieldExpr = ExprYield () Nothing (Just varX)
          yieldFromExpr = ExprYieldFrom () varX
          arrowExpr = ExprArrowFunction () [] False False [] Nothing varX
          throwExpr = ExprThrow () varX
          incExpr = ExprInclude () IncInclude (ExprLit () (LitString () "a.php" "'a.php'"))
          constructs = [ ("yield", yieldExpr, "yield $x")
                       , ("yield from", yieldFromExpr, "yield from $x")
                       , ("arrow function", arrowExpr, "fn () => $x")
                       , ("throw", throwExpr, "throw $x")
                       , ("include", incExpr, "include 'a.php'")
                       ]
      mapM_ (\(name, construct, raw) -> do
        -- Binary operands
        let binLhs = ExprBinary () OpAdd construct litOne
        let binRhs = ExprBinary () OpAdd litOne construct
        assertEqual (name ++ " binary lhs has parens") (T.pack ("((" ++ raw ++ ") + 1)")) (prettyPrintExpr binLhs)
        assertEqual (name ++ " binary rhs has parens") (T.pack ("(1 + (" ++ raw ++ "))")) (prettyPrintExpr binRhs)

        -- Unary operand
        let unExpr = ExprUnary () OpBoolNot construct
        assertEqual (name ++ " unary operand has parens") (T.pack ("!(" ++ raw ++ ")")) (prettyPrintExpr unExpr)

        -- Ternary operands
        let ternCond = ExprTernary () construct (Just litOne) litTwo
        let ternThen = ExprTernary () litOne (Just construct) litTwo
        let ternElse = ExprTernary () litOne (Just litTwo) construct
        assertEqual (name ++ " ternary cond has parens") (T.pack ("((" ++ raw ++ ") ? 1 : 2)")) (prettyPrintExpr ternCond)
        assertEqual (name ++ " ternary then has parens") (T.pack ("(1 ? (" ++ raw ++ ") : 2)")) (prettyPrintExpr ternThen)
        assertEqual (name ++ " ternary else has parens") (T.pack ("(1 ? 2 : (" ++ raw ++ "))")) (prettyPrintExpr ternElse)

        -- Null coalesce operands
        let coalLhs = ExprNullCoalesce () construct litTwo
        let coalRhs = ExprNullCoalesce () litOne construct
        assertEqual (name ++ " coalesce lhs has parens") (T.pack ("((" ++ raw ++ ") ?? 2)")) (prettyPrintExpr coalLhs)
        assertEqual (name ++ " coalesce rhs has parens") (T.pack ("(1 ?? (" ++ raw ++ "))")) (prettyPrintExpr coalRhs)
        ) constructs

  , testCase "prettyPrintExpr and prettyPrintStmt on top-level and statement-level constructs do not over-parenthesize (Issue #112)" $ do
      let varX = ExprVar () (SimpleVar () (VarName () "x"))
          yieldExpr = ExprYield () Nothing (Just varX)
          yieldFromExpr = ExprYieldFrom () varX
          arrowExpr = ExprArrowFunction () [] False False [] Nothing varX
          throwExpr = ExprThrow () varX
          incExpr = ExprInclude () IncInclude (ExprLit () (LitString () "a.php" "'a.php'"))
          constructs = [ ("yield", yieldExpr, "yield $x")
                       , ("yield from", yieldFromExpr, "yield from $x")
                       , ("arrow function", arrowExpr, "fn () => $x")
                       , ("throw", throwExpr, "throw $x")
                       , ("include", incExpr, "include 'a.php'")
                       ]
      mapM_ (\(name, construct, raw) -> do
        assertEqual (name ++ " top-level expr has no outer parens") (T.pack raw) (prettyPrintExpr construct)
        assertEqual (name ++ " statement level has no outer parens") (T.pack (raw ++ ";")) (prettyPrintStmt (StmtExpr () construct))
        ) constructs

  , testCase "prettyPrintExpr renders list(...) destructuring constructs (Issue #125)" $ do
      let varA = ExprVar () (SimpleVar () (VarName () "a"))
          varB = ExprVar () (SimpleVar () (VarName () "b"))
          varC = ExprVar () (SimpleVar () (VarName () "c"))
          varArr = ExprVar () (SimpleVar () (VarName () "arr"))
          litKey = ExprLit () (LitString () "k" "'k'")
          itemA = ArrayItem () Nothing varA False False
          itemB = ArrayItem () Nothing varB False False
          itemC = ArrayItem () Nothing varC False False
          itemEmpty = ArrayItemEmpty ()
          itemKeyed = ArrayItem () (Just litKey) varA False False
          itemRef = ArrayItem () Nothing varA False True
          itemKeyedRef = ArrayItem () (Just litKey) varA False True
          contexts =
            [ ("empty list", ExprList () [], "list()")
            , ("simple list", ExprList () [itemA, itemB], "list($a, $b)")
            , ("keyed list", ExprList () [itemKeyed], "list('k' => $a)")
            , ("nested list", ExprList () [itemA, ArrayItem () Nothing (ExprList () [itemB, itemC]) False False], "list($a, list($b, $c))")
            , ("omitted slot", ExprList () [itemA, itemEmpty, itemB], "list($a, , $b)")
            , ("leading omitted slot", ExprList () [itemEmpty, itemB], "list(, $b)")
            , ("assignment target", ExprAssign () Nothing (ExprList () [itemA, itemB]) varArr, "list($a, $b) = $arr")
            , ("array omitted slot", ExprArray () [itemA, itemEmpty, itemB], "[$a, , $b]")
            , ("array leading omitted slot", ExprArray () [itemEmpty, itemB], "[, $b]")
            , ("array destructuring assignment", ExprAssign () Nothing (ExprArray () [itemA, itemEmpty, itemB]) varArr, "[$a, , $b] = $arr")
            , ("by-reference item", ExprArray () [itemRef], "[&$a]")
            , ("mixed value and by-reference", ExprArray () [itemA, itemRef], "[$a, &$a]")
            , ("keyed by-reference item", ExprArray () [itemKeyedRef], "['k' => &$a]")
            ]
      mapM_ (\(name, expr, expected) -> do
        let printed = prettyPrintExpr expr
        assertEqual name expected printed
        case expr of
          ExprList {} -> pure ()
          _ -> case parseExpression "test.php" printed of
            Left err -> assertFailure (name ++ ": " ++ show (formatParseError err))
            Right reparsed ->
              assertEqual (name ++ " round-trip") (stripAnnotations expr) (stripAnnotations reparsed)
        ) contexts

  , testCase "prettyPrintExpr on clone-with formats arbitrary payloads (Issue #131)" $ do
      let varObj = ExprVar () (SimpleVar () (VarName () "obj"))
          varMods = ExprVar () (SimpleVar () (VarName () "mods"))
          litKey = ExprLit () (LitString () "k" "'k'")
          litVal = ExprLit () (LitInt () 42 "42")
          arrMod = ExprArray () [ArrayItem () (Just litKey) litVal False False]
          callMod = ExprCall () (ExprConstFetch () (QualifiedName () NameUnqualified ["getMods"])) (ArgsList [])
          contexts =
            [ ("clone without payload", ExprClone () varObj Nothing, "clone $obj")
            , ("clone with variable", ExprClone () varObj (Just varMods), "clone($obj, $mods)")
            , ("clone with array", ExprClone () varObj (Just arrMod), "clone($obj, ['k' => 42])")
            , ("clone with call", ExprClone () varObj (Just callMod), "clone($obj, getMods())")
            ]
      mapM_ (\(name, expr, expected) -> do
        let printed = prettyPrintExpr expr
        assertEqual name expected printed
        case parseExpression "test.php" printed of
          Left err -> assertFailure (name ++ ": " ++ show (formatParseError err))
          Right reparsed ->
            assertEqual (name ++ " round-trip") (stripAnnotations expr) (stripAnnotations reparsed)
        ) contexts

  , testCase "prettyPrintExpr renders by-reference assignment (Issue #138)" $ do
      let varA = ExprVar () (SimpleVar () (VarName () "a"))
          varB = ExprVar () (SimpleVar () (VarName () "b"))
          call = ExprCall () (ExprConstFetch () (QualifiedName () NameUnqualified ["foo"])) (ArgsList [])
          contexts =
            [ ("variable source", ExprAssignRef () varA varB, "$a =& $b")
            , ("call source", ExprAssignRef () varA call, "$a =& foo()")
            , ("property target", ExprAssignRef () (ExprPropertyFetch () varA (MemberIdent (Ident () "p"))) varB, "$a->p =& $b")
            , ("operand position", ExprBinary () OpBoolOr (ExprAssignRef () varA varB) varB, "(($a =& $b) || $b)")
            ]
      mapM_ (\(name, expr, expected) -> do
        let printed = prettyPrintExpr expr
        assertEqual name expected printed
        case parseExpression "test.php" printed of
          Left err -> assertFailure (name ++ ": " ++ show (formatParseError err))
          Right reparsed ->
            assertEqual (name ++ " round-trip") (stripAnnotations expr) (stripAnnotations reparsed)
        ) contexts

  , testCase "prettyPrint on interpolated array dimension with unquoted string key preserves string key (Issue #233)" $ do
      let cases =
            [ ("simple unquoted key", "\"$a[k]\"", "\"$a[k]\"")
            , ("simple unquoted key with underscore and digits", "\"$a[k_1]\"", "\"$a[k_1]\"")
            , ("mixed complex and simple interpolation", "\"{$a['k']} $a[k]\"", "\"{$a['k']} $a[k]\"")
            , ("control: numeric key", "\"$a[0]\"", "\"{$a[0]}\"")
            , ("control: variable key", "\"$a[$k]\"", "\"{$a[$k]}\"")
            , ("control: already quoted key", "\"{$a['k']}\"", "\"{$a['k']}\"")
            ]
      forM_ cases $ \(label, src, expected) -> do
        case parseExpression "test.php" src of
          Left err -> assertFailure (label ++ ": parse failed: " ++ show (formatParseError err))
          Right ast -> do
            let printed = prettyPrintExpr ast
            assertEqual (label ++ ": printed form") expected printed
            case parseExpression "reparsed.php" printed of
              Left err -> assertFailure (label ++ ": reparse failed: " ++ show (formatParseError err))
              Right reparsed ->
                assertEqual (label ++ ": round-trip AST") (stripAnnotations ast) (stripAnnotations reparsed)

      -- Standalone ExprArrayAccess with unquoted LitString is quoted to preserve string semantics outside interpolation
      let varA = ExprVar () (SimpleVar () (VarName () "a"))
          litKey = ExprLit () (LitString () "k" "k")
          arrAccess = ExprArrayAccess () varA (Just litKey)
      assertEqual "standalone array access with unquoted LitString quotes the key" "$a['k']" (prettyPrintExpr arrAccess)

      -- Program round-trip preserves working code
      let progSrc = "<?php\n$a = ['k' => 'v'];\necho \"$a[k]\";\n"
      case parseProgram "test.php" progSrc of
        Left err -> assertFailure ("program parse failed: " ++ show (formatParseError err))
        Right progAst -> do
          let progPrinted = prettyPrint progAst
          assertBool "program prettyPrint retains unquoted simple interpolation $a[k]" ("$a[k]" `T.isInfixOf` progPrinted)
          assertBool "program prettyPrint does not emit constant fetch {$a[k]}" (not ("{$a[k]}" `T.isInfixOf` progPrinted))
          case parseProgram "reparsed.php" progPrinted of
            Left err -> assertFailure ("program reparse failed: " ++ show (formatParseError err))
            Right reparsedProg ->
              assertEqual "program round-trip AST matches" (stripAnnotations progAst) (stripAnnotations reparsedProg)

  , testCase "prettyPrint emits newlines inside strings, inline HTML and comments verbatim in nested blocks (Issue #373)" $ do
      let cases =
            [ ("single-quoted string in a function"
              , "<?php\nfunction f() {\n    return 'a\nb';\n}\n"
              , "'a\nb'" )
            , ("interpolated string in a method"
              , "<?php\nclass A {\n    public function m($x) {\n        return \"a\n$x\n  {$x}b\";\n    }\n}\n"
              , "\"a\n{$x}\n  {$x}b\"" )
            , ("inline HTML in a foreach"
              , "<?php foreach ([1] as $e) { ?>\n<b>\n</b>\n<?php }\n"
              , "?><b>\n</b>\n<?php" )
            , ("method docblock"
              , "<?php\nclass A\n{\n    /**\n     * Doc.\n     */\n    public function m() {}\n}\n"
              , "/**\n     * Doc.\n     */" )
            , ("block comment in an if"
              , "<?php\nif ($a) {\n    /* one\n  two */\n    f();\n}\n"
              , "/* one\n  two */" )
            ]
      forM_ cases $ \(label, src, verbatim) ->
        case parseProgram "issue-373.php" src of
          Left err -> assertFailure (label ++ ": parse failed: " ++ show (formatParseError err))
          Right ast -> do
            let printed = prettyPrint ast
            assertBool (label ++ ": contents emitted verbatim in " ++ show printed) (verbatim `T.isInfixOf` printed)
            case parseProgram "reparsed.php" printed of
              Left err -> assertFailure (label ++ ": reparse failed: " ++ show (formatParseError err))
              Right reparsed -> do
                assertEqual (label ++ ": round-trip AST") (stripAnnotations ast) (stripAnnotations reparsed)
                assertEqual (label ++ ": printing is idempotent") printed (prettyPrint reparsed)

  , testCase "prettyPrint keeps a leading newline of inline HTML after a close tag (Issue #375)" $ do
      let cases =
            [ ("second CRLF after a close tag", "<?php echo 1; ?>\r\n\r\nHTML", "\r\nHTML")
            , ("second LF after a close tag", "<?php echo 1; ?>\n\nHTML", "\nHTML")
            , ("second CR after a close tag", "<?php echo 1; ?>\r\rHTML", "\rHTML")
            , ("LF after CRLF in a foreach", "<?php foreach ([1] as $e) { ?>\r\n\n<b><?php }", "\n<b>")
            ]
      forM_ cases $ \(label, src, html) ->
        case parseProgram "issue-375.php" src of
          Left err -> assertFailure (label ++ ": parse failed: " ++ show (formatParseError err))
          Right ast -> do
            let printed = prettyPrint ast
            assertBool (label ++ ": HTML emitted after a separator in " ++ show printed)
              (("?>\n" <> html) `T.isInfixOf` printed)
            case parseProgram "reparsed.php" printed of
              Left err -> assertFailure (label ++ ": reparse failed: " ++ show (formatParseError err))
              Right reparsed -> do
                assertEqual (label ++ ": round-trip AST") (stripAnnotations ast) (stripAnnotations reparsed)
                assertEqual (label ++ ": printing is idempotent") printed (prettyPrint reparsed)

  , testCase "prettyPrint adds no separator where no newline needs protecting (Issue #375)" $ do
      let cases =
            [ ("HTML-only program", "\nHTML\n", "\nHTML\n")
            , ("initial HTML", "\nHTML<?php echo 1;", "\nHTML<?php\n\necho 1;")
            , ("ordinary HTML after a close tag", "<?php echo 1; ?>HTML", "<?php\n\necho 1;\n?>HTML<?php")
            ]
      forM_ cases $ \(label, src, expected) ->
        case parseProgram "issue-375.php" src of
          Left err -> assertFailure (label ++ ": parse failed: " ++ show (formatParseError err))
          Right ast -> assertEqual label expected (prettyPrint ast)

  , testCase "prettyPrintStmt keeps a leading newline of inline HTML (Issue #375)" $
      assertEqual "separator protects the stored newline"
        "?>\n\nHTML<?php"
        (prettyPrintStmt (StmtInlineHtml () "\nHTML"))

  , testGroup "HasLeadingTrivia explicit instances (Issue #406)"
      [ testCase "original program prints its leading comment" $ do
          case parseProgram "issue-406.php" "<?php\n// keep me\nfunction f() {}\n" of
            Left err -> assertFailure (show (formatParseError err))
            Right ast ->
              assertBool "original prints // keep me"
                ("// keep me" `T.isInfixOf` prettyPrint ast)
      , testCase "pair-wrapped annotations print exactly as the original" $ do
          case parseProgram "issue-406.php" "<?php\n// keep me\nfunction f() {}\n" of
            Left err -> assertFailure (show (formatParseError err))
            Right ast ->
              assertEqual "pair decoration preserves printed output"
                (prettyPrint ast)
                (prettyPrint (mapAnnotation (\ann -> (ann, ())) ast))
      , testCase "nested pair decoration delegates to the first component" $ do
          case parseProgram "issue-406.php" "<?php\n// keep me\nfunction f() {}\n" of
            Left err -> assertFailure (show (formatParseError err))
            Right ast ->
              assertEqual "nested pair decoration preserves printed output"
                (prettyPrint ast)
                (prettyPrint (mapAnnotation (\ann -> ((ann, ()), ())) ast))
      , testCase "pair with an arbitrary second component delegates to the first" $ do
          case parseProgram "issue-406.php" "<?php\n// keep me\nfunction f() {}\n" of
            Left err -> assertFailure (show (formatParseError err))
            Right ast ->
              assertEqual "second component does not affect trivia"
                (prettyPrint ast)
                (prettyPrint (mapAnnotation (\ann -> (ann, 42 :: Int)) ast))
      , testCase "stripAnnotations deliberately discards comments" $ do
          case parseProgram "issue-406.php" "<?php\n// keep me\nfunction f() {}\n" of
            Left err -> assertFailure (show (formatParseError err))
            Right ast ->
              assertBool "stripped program does not print // keep me"
                (not ("// keep me" `T.isInfixOf` prettyPrint (stripAnnotations ast)))
      , testCase "Program Span remains printable without comments" $ do
          case parseProgram "issue-406.php" "<?php\n// keep me\nfunction f() {}\n" of
            Left err -> assertFailure (show (formatParseError err))
            Right ast -> do
              let printed = prettyPrint (mapAnnotation annValue ast)
              assertBool "Span program prints the function" ("function f" `T.isInfixOf` printed)
              assertBool "Span program does not print // keep me"
                (not ("// keep me" `T.isInfixOf` printed))
      , testCase "Program (Span, ()) remains printable without comments" $ do
          case parseProgram "issue-406.php" "<?php\n// keep me\nfunction f() {}\n" of
            Left err -> assertFailure (show (formatParseError err))
            Right ast -> do
              let printed = prettyPrint (mapAnnotation (\sp -> (sp, ())) (mapAnnotation annValue ast))
              assertBool "(Span, ()) program prints the function" ("function f" `T.isInfixOf` printed)
              assertBool "(Span, ()) program does not print // keep me"
                (not ("// keep me" `T.isInfixOf` printed))
      , testCase "pair-wrapped statement prints exactly as the original" $ do
          case parseStatement "issue-406.php" "// keep me\necho 1;" of
            Left err -> assertFailure (show (formatParseError err))
            Right stmt ->
              assertEqual "pair decoration preserves statement output"
                (prettyPrintStmt stmt)
                (prettyPrintStmt (mapAnnotation (\ann -> (ann, ())) stmt))
      , testCase "pair-wrapped expression prints exactly as the original" $ do
          case parseExpression "issue-406.php" "// keep me\n$x" of
            Left err -> assertFailure (show (formatParseError err))
            Right expr ->
              assertEqual "pair decoration preserves expression output"
                (prettyPrintExpr expr)
                (prettyPrintExpr (mapAnnotation (\ann -> (ann, ())) expr))
      , testCase "pair-wrapped type prints exactly as the original" $ do
          let ann = Annotated emptySpan [CommentLine " keep me"]
          let plain = Annotated emptySpan [] :: Annotated Span
          let typ = SimpleType ann (QualifiedName plain NameUnqualified ["Foo"])
          let wrapped = mapAnnotation (\a -> (a, ())) typ :: Type (Annotated Span, ())
          assertEqual "pair decoration preserves type output"
            (prettyPrintType typ)
            (prettyPrintType wrapped)
          assertBool "type output contains // keep me" ("// keep me" `T.isInfixOf` prettyPrintType wrapped)
      , testCase "custom annotation with an explicit instance prints its comments" $ do
          case parseProgram "issue-406.php" "<?php\n// keep me\nfunction f() {}\n" of
            Left err -> assertFailure (show (formatParseError err))
            Right ast ->
              assertEqual "custom instance preserves printed output"
                (prettyPrint ast)
                (prettyPrint (mapAnnotation MyAnnotation ast))
      ]
  ]

-- | A custom annotation type that explicitly opts into trivia support by
-- delegating to the 'Annotated' annotation it wraps (Issue #406). The
-- negative counterpart (a custom type with no such instance) cannot be
-- written here because it must not compile at a printing call site; it is
-- recorded in @test/fixtures/HasLeadingTriviaNegative.hs@ and checked by
-- @scripts/check-has-leading-trivia.sh@.
newtype MyAnnotation = MyAnnotation (Annotated Span)

instance HasLeadingTrivia MyAnnotation where
  leadingTrivia (MyAnnotation ann) = leadingTrivia ann
