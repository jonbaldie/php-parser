{-# LANGUAGE OverloadedStrings #-}

-- |
-- Module      : Test.Gen.PHPMutation
-- Description : Near-miss PHP programs, for the rejection half of the oracle
--
-- "Test.Gen.PHPSource" emits only valid programs. On a valid-only corpus every
-- differential property collapses into the same trivially-true assertion: the
-- interpreter accepts everything, and the library accepts everything. The
-- oracle can only say something new about /rejection/ if it is given programs
-- worth rejecting.
--
-- This module supplies them. A 'Mutation' is a small, targeted perturbation of
-- a catalogue-rendered snippet -- moving a return-only type into parameter
-- position, duplicating a declared member name, attaching a modifier the
-- grammar forbids, giving a variadic a default -- chosen so the result is
-- something a PHP programmer might plausibly write and PHP nonetheless rejects.
--
-- Mutations are derived from the feature catalogue rather than hand-written as
-- standalone programs: each names the feature it perturbs and rewrites that
-- feature's own rendered text, so the near-miss inherits whatever the catalogue
-- currently emits. 'mutatedApplied' reports whether the rewrite found its
-- anchor, which turns catalogue drift into a failing test rather than silently
-- skipped coverage.
module Test.Gen.PHPMutation
  ( -- * Mutations
    Mutation (..)
  , LibraryStance (..)
  , allMutations
  , mutationsUpTo

    -- * Known divergences
  , Decision (..)
  , Detectability (..)
  , KnownDivergence (..)
  , knownDivergences

    -- * Mutated programs
  , MutatedProgram (..)
  , renderMutated
  , genMutatedProgram
  , genMutationOf
  , shrinkMutatedProgram
  ) where

import Data.List (intercalate)
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import Test.Gen.PHPSource
import Test.QuickCheck

--------------------------------------------------------------------------------
-- Mutations
--------------------------------------------------------------------------------

-- | What the library currently does with this near-miss, pinned so that the
-- differential properties are two-sided.
--
-- A 'Caught' mutation asserts the library agrees with PHP. A 'KnownFalseAccept'
-- asserts it does /not/ -- so fixing the underlying bug fails this suite and
-- forces the stance to be updated in the same change. Neither direction can
-- drift unnoticed.
data LibraryStance
  = -- | The library rejects it too.
    Caught
  | -- | The library accepts it. The reason is quoted in the failure when the
    -- divergence disappears.
    KnownFalseAccept String
  deriving (Eq, Show)

data Mutation = Mutation
  { mutationName :: String
  , -- | The catalogue feature whose rendered text is perturbed.
    mutationFeature :: String
  , -- | What PHP says, recorded so a counterexample names the rule being broken.
    mutationPHPRule :: String
  , mutationStance :: LibraryStance
  , mutationRewrite :: Text -> Maybe Text
  }

-- | Mutations carry a rewrite function, so only the identifying fields are
-- shown. A counterexample that needs the perturbed source shows the
-- 'MutatedProgram' instead.
instance Show Mutation where
  show m = mutationName m ++ " (perturbs " ++ mutationFeature m ++ ")"

-- | Mutations whose target feature exists in PHP @v@'s grammar.
mutationsUpTo :: PHPVersion -> [Mutation]
mutationsUpTo v = filter available allMutations
  where
    available m = case featureByName (mutationFeature m) of
      Nothing -> False
      Just f -> featureSince f <= v

-- | Replace the first occurrence, or fail if the anchor is not there.
replaceFirst :: Text -> Text -> Text -> Maybe Text
replaceFirst anchor replacement src = case T.breakOn anchor src of
  (_, rest) | T.null rest -> Nothing
  (before, rest) -> Just (before <> replacement <> T.drop (T.length anchor) rest)

-- | The first parameter of the @mixedArgs@ function the @functions@ feature
-- renders. Every parameter-type mutation rewrites this one anchor.
firstParam :: Text
firstParam = "(mixed $a, iterable $b"

paramType :: String -> Text -> String -> LibraryStance -> Mutation
paramType name ty rule stance =
  Mutation
    { mutationName = name
    , mutationFeature = "functions"
    , mutationPHPRule = rule
    , mutationStance = stance
    , mutationRewrite = replaceFirst firstParam ("(" <> ty <> " $a, iterable $b")
    }

allMutations :: [Mutation]
allMutations =
  [ -- Issue #325: an intersection may be a union member only when parenthesized.
    paramType
      "unparenthesized-dnf-before-union"
      "A&B|C"
      "syntax error, unexpected token \"|\""
      Caught
  , paramType
      "unparenthesized-dnf-after-union"
      "A|B&C"
      "syntax error, unexpected token \"&\""
      Caught
  , -- Return-only types moved into parameter position.
    paramType
      "static-in-parameter-position"
      "static"
      "Cannot use the static modifier on a parameter"
      (KnownFalseAccept "the library accepts `static` as a parameter type")
  , paramType
      "static-union-in-parameter-position"
      "self|static|null"
      "syntax error, unexpected token \"static\""
      (KnownFalseAccept "the library accepts `self|static|null` as a parameter type")
  , paramType
      "never-in-parameter-position"
      "never"
      "never cannot be used as a parameter type"
      (KnownFalseAccept "the library accepts `never` as a parameter type")
  , paramType
      "void-in-parameter-position"
      "void"
      "void cannot be used as a parameter type"
      (KnownFalseAccept "the library accepts `void` as a parameter type")
  , paramType
      "nullable-mixed-parameter"
      "?mixed"
      "Type mixed cannot be marked as nullable since mixed already includes null"
      (KnownFalseAccept "the library accepts `?mixed`")
  , Mutation
      { mutationName = "variadic-parameter-with-default"
      , mutationFeature = "functions"
      , mutationPHPRule = "Variadic parameter cannot have a default value"
      , mutationStance = KnownFalseAccept "the library accepts a default on a variadic parameter"
      , mutationRewrite = replaceFirst "int ...$rest)" "int ...$rest = 1)"
      }
  , -- Modifier combinations that are individually legal.
    Mutation
      { mutationName = "final-private-class-constant"
      , mutationFeature = "classes"
      , mutationPHPRule = "Private constant cannot be final as it is not visible to other classes"
      , mutationStance = KnownFalseAccept "the library accepts `final private const`"
      , mutationRewrite = replaceFirst "    public const VERSION = '1.0';" "    final private const VERSION = '1.0';"
      }
  , Mutation
      { mutationName = "abstract-final-class"
      , mutationFeature = "classes"
      , mutationPHPRule = "Cannot use the final modifier on an abstract class"
      , mutationStance = Caught
      , mutationRewrite = replaceFirst "abstract class Base" "abstract final class Base"
      }
  , Mutation
      { mutationName = "untyped-readonly-property"
      , mutationFeature = "classes"
      , mutationPHPRule = "Readonly property must have type"
      , mutationStance = Caught
      , mutationRewrite = replaceFirst "    public readonly string $id;" "    public readonly $id;"
      }
  , Mutation
      { mutationName = "readonly-static-property"
      , mutationFeature = "classes"
      , mutationPHPRule = "Static property cannot be readonly"
      , mutationStance = Caught
      , mutationRewrite = replaceFirst "    protected static int $count = 0;" "    public readonly static int $count;"
      }
  , Mutation
      { mutationName = "unhooked-abstract-property"
      , mutationFeature = "classes"
      , mutationPHPRule = "Only hooked properties may be declared abstract"
      , mutationStance = Caught
      , mutationRewrite = replaceFirst "    protected static int $count = 0;" "    abstract protected int $count;"
      }
  , Mutation
      { mutationName = "untyped-asymmetric-property"
      , mutationFeature = "84-asymmetric-visibility"
      , mutationPHPRule = "Property with asymmetric visibility must have type"
      , mutationStance = Caught
      , mutationRewrite = replaceFirst " string $varied = '';" " $varied = '';"
      }
  , Mutation
      { mutationName = "untyped-asymmetric-promoted-property"
      , mutationFeature = "84-asymmetric-visibility"
      , mutationPHPRule = "Property with asymmetric visibility must have type"
      , mutationStance = Caught
      , mutationRewrite = replaceFirst "public private(set) readonly string $owner = ''" "public private(set) $owner = ''"
      }
  , -- Duplicate members within one class. These need a per-declaration member
    -- table, not a program-wide symbol table, so they are in contract.
    Mutation
      { mutationName = "duplicate-class-constant"
      , mutationFeature = "classes"
      , mutationPHPRule = "Cannot redefine class constant"
      , mutationStance = KnownFalseAccept "the library accepts a class constant declared twice"
      , mutationRewrite =
          replaceFirst
            "    public const VERSION = '1.0';"
            "    public const VERSION = '1.0';\n    public const VERSION = '2.0';"
      }
  , Mutation
      { mutationName = "duplicate-property"
      , mutationFeature = "classes"
      , mutationPHPRule = "Cannot redeclare property"
      , mutationStance = KnownFalseAccept "the library accepts a property declared twice"
      , mutationRewrite =
          replaceFirst
            "    protected static int $count = 0;"
            "    protected static int $count = 0;\n    protected static int $count = 1;"
      }
  , Mutation
      { mutationName = "duplicate-method"
      , mutationFeature = "classes"
      , mutationPHPRule = "Cannot redeclare method"
      , mutationStance = KnownFalseAccept "the library accepts a method declared twice"
      , mutationRewrite =
          replaceFirst
            "    abstract protected function describe(): string;"
            ( T.intercalate
                "\n"
                [ "    abstract protected function describe(): string;"
                , ""
                , "    public function twice(): int {"
                , "        return 1;"
                , "    }"
                , ""
                , "    public function twice(): int {"
                , "        return 2;"
                , "    }"
                ]
            )
      }
  , -- A property declaration may contain one get hook and one set hook, but
    -- PHP rejects a second hook of either kind within the same declaration.
    Mutation
      { mutationName = "duplicate-property-hook"
      , mutationFeature = "84-property-hooks"
      , mutationPHPRule = "Cannot redeclare property hook \"get\""
      , mutationStance = Caught
      , mutationRewrite =
          replaceFirst
            "        get => $this->raw;"
            "        get => $this->raw;\n        get => $this->raw;"
      }
  , -- Property hooks are an instance-property feature only.
    Mutation
      { mutationName = "static-hooked-property"
      , mutationFeature = "84-property-hooks"
      , mutationPHPRule = "Cannot declare hooks for static property"
      , mutationStance = Caught
      , mutationRewrite = replaceFirst "    public float $celsius {" "    public static float $celsius {"
      }
  , -- Hooks on a promoted property follow the same readonly and body rules.
    Mutation
      { mutationName = "readonly-hooked-promoted-property"
      , mutationFeature = "84-property-hooks"
      , mutationPHPRule = "Hooked properties cannot be readonly"
      , mutationStance = Caught
      , mutationRewrite = replaceFirst "        public int $value = 0 {" "        public readonly int $value = 0 {"
      }
  , Mutation
      { mutationName = "bodyless-hook-on-promoted-property"
      , mutationFeature = "84-property-hooks"
      , mutationPHPRule = "Non-abstract property hook must have a body"
      , mutationStance = Caught
      , mutationRewrite = replaceFirst "            final get => $this->value;" "            final get;"
      }
  , -- A bodyless hook makes the property abstract, and an abstract property
    -- needs at least one bodyless hook.
    Mutation
      { mutationName = "bodyless-hook-on-concrete-property"
      , mutationFeature = "84-property-hooks"
      , mutationPHPRule = "Non-abstract property hook must have a body"
      , mutationStance = Caught
      , mutationRewrite = replaceFirst "        set => (int) $value;" "        set;"
      }
  , Mutation
      { mutationName = "abstract-property-without-abstract-hook"
      , mutationFeature = "84-property-hooks"
      , mutationPHPRule = "Abstract property must specify at least one abstract hook"
      , mutationStance = Caught
      , mutationRewrite =
          replaceFirst
            "    abstract public string $name { get; }"
            "    abstract public string $name { get => 'named'; }"
      }
  , -- Members where the declaration kind forbids them.
    Mutation
      { mutationName = "abstract-private-method"
      , mutationFeature = "classes"
      , mutationPHPRule = "Abstract function cannot be declared private"
      , mutationStance = Caught
      , mutationRewrite =
          replaceFirst
            "    abstract protected function describe(): string;"
            "    abstract private function describe(): string;"
      }
  , Mutation
      { mutationName = "abstract-method-in-non-abstract-class"
      , mutationFeature = "classes"
      , mutationPHPRule = "Class must be declared abstract to declare abstract methods"
      , mutationStance = Caught
      , mutationRewrite =
          replaceFirst
            "abstract class Base"
            "class Base"
      }
  , Mutation
      { mutationName = "abstract-property-in-non-abstract-class"
      , mutationFeature = "84-property-hooks"
      , mutationPHPRule = "Class must be declared abstract to declare abstract properties"
      , mutationStance = Caught
      , mutationRewrite =
          replaceFirst
            "abstract class Named"
            "class Named"
      }
  , Mutation
      { mutationName = "abstract-method-in-enum"
      , mutationFeature = "enums"
      , mutationPHPRule = "Enum method must not be abstract"
      , mutationStance = Caught
      , mutationRewrite =
          replaceFirst
            "    case Draft;"
            "    case Draft;\n\n    abstract public function extra(): string;"
      }
  , Mutation
      { mutationName = "abstract-method-in-anonymous-class"
      , mutationFeature = "83-anonymous-readonly-classes"
      , mutationPHPRule = "Anonymous class method must not be abstract"
      , mutationStance = Caught
      , mutationRewrite =
          replaceFirst
            "= new readonly class {"
            "= new readonly class {\n    abstract public function extra(): string;"
      }
  , Mutation
      { mutationName = "property-in-interface"
      , mutationFeature = "interfaces-and-traits"
      , mutationPHPRule = "Interfaces may only include hooked properties"
      , mutationStance = Caught
      , mutationRewrite =
          replaceFirst
            "    public function describe(): string;"
            "    public int $plain;\n\n    public function describe(): string;"
      }
  , -- New-in-initializers (PHP 8.1) stops short of member constants.
    Mutation
      { mutationName = "new-in-member-constant"
      , mutationFeature = "82-trait-constants"
      , mutationPHPRule = "New expressions are not supported in this context"
      , mutationStance = Caught
      , mutationRewrite =
          replaceFirst
            "    public const EDITION = 'community';"
            "    public const EDITION = new \\ArrayObject();"
      }
  , Mutation
      { mutationName = "property-in-enum"
      , mutationFeature = "enums"
      , mutationPHPRule = "Enum cannot include properties"
      , mutationStance = Caught
      , mutationRewrite = replaceFirst "    case Draft;" "    public int $weight = 0;\n\n    case Draft;"
      }
  , Mutation
      { mutationName = "value-on-unbacked-enum-case"
      , mutationFeature = "enums"
      , mutationPHPRule = "Case of non-backed enum must not have a value"
      , mutationStance = Caught
      , mutationRewrite = replaceFirst "    case Draft;" "    case Draft = 1;"
      }
  , -- A heredoc closer indented deeper than its body (Issue #240). The valid
    -- snippet closes at the body's own indentation; pushing the closer two
    -- columns further right leaves every body line short of it.
    Mutation
      { mutationName = "over-indented-heredoc-closer"
      , mutationFeature = "heredoc-and-nowdoc"
      , mutationPHPRule = "Invalid body indentation level"
      , mutationStance = Caught
      , mutationRewrite = replaceFirst "\n    TEXT;" "\n      TEXT;"
      }
  , -- A heredoc body line indented with the other whitespace character
    -- (Issue #262). The closer is space-indented, so retyping one body line's
    -- indentation as a tab leaves it the same depth in columns and still
    -- wrong: PHP compares the characters, not the width.
    Mutation
      { mutationName = "mixed-indentation-heredoc-body"
      , mutationFeature = "heredoc-and-nowdoc"
      , mutationPHPRule = "Invalid indentation - tabs and spaces cannot be mixed"
      , mutationStance = Caught
      , mutationRewrite = replaceFirst "\n    second line" "\n\tsecond line"
      }
  , -- A second open tag met while already in code mode (Issue #271). PHP
    -- leaves code mode only at a close tag, so a mid-code `<?php` is an
    -- ordinary `<` and a parse error rather than a silent transition.
    Mutation
      { mutationName = "mid-code-open-tag"
      , mutationFeature = "functions"
      , mutationPHPRule = "syntax error, unexpected token \"<\""
      , mutationStance = Caught
      , mutationRewrite = replaceFirst "function mixedArgs" "<?php function mixedArgs"
      }
  , -- A short echo tag met in code mode (Issue #271). Like any other open
    -- tag, <?= opens a PHP region only out of HTML mode, so mid-code it is
    -- an ordinary `<` too.
    Mutation
      { mutationName = "mid-code-short-echo-tag"
      , mutationFeature = "functions"
      , mutationPHPRule = "syntax error, unexpected token \"<\""
      , mutationStance = Caught
      , mutationRewrite = replaceFirst "function mixedArgs" "<?= 1; function mixedArgs"
      }
  ]

--------------------------------------------------------------------------------
-- Mutated programs
--------------------------------------------------------------------------------

-- | A valid program with one mutated snippet appended.
--
-- The mutated snippet is always last, so shrinking can strip the surrounding
-- context down to nothing without removing the construct under test.
data MutatedProgram = MutatedProgram
  { mutatedMutation :: Mutation
  , -- | 'False' when the rewrite could not find its anchor, which means the
    -- catalogue has drifted away from the mutation.
    mutatedApplied :: Bool
  , mutatedProgram :: PHPProgram
  }

renderMutated :: MutatedProgram -> Text
renderMutated = renderProgram . mutatedProgram

instance Show MutatedProgram where
  show m =
    unlines
      [ "mutation: " <> mutationName (mutatedMutation m)
      , "perturbs: " <> mutationFeature (mutatedMutation m)
      , "PHP rule: " <> mutationPHPRule (mutatedMutation m)
      , "applied: " <> show (mutatedApplied m)
      , "context features: "
          <> intercalate ", " (map snippetFeature (programSnippets (mutatedProgram m)))
      , "--- source ---"
      , T.unpack (renderMutated m)
      , "--- end source ---"
      ]

-- | A random mutation available in PHP @v@, applied to a random PHP @v@ program.
genMutatedProgram :: PHPVersion -> Gen MutatedProgram
genMutatedProgram v = do
  m <- elements (mutationsUpTo v)
  genMutationOf v m

-- | The same, with the mutation fixed. Used to prove every mutation is
-- reachable and to pin each one's stance.
genMutationOf :: PHPVersion -> Mutation -> Gen MutatedProgram
genMutationOf v m = do
  base <- genProgram v
  target <- maybe (pure Nothing) (fmap Just . renderFeature mutantIndex) (featureByName (mutationFeature m))
  pure $ case target >>= \s -> (,) s <$> mutationRewrite m (snippetText s) of
    Nothing -> MutatedProgram m False base
    Just (s, mutated) -> MutatedProgram m True (appendSnippet s {snippetText = mutated} base)
  where
    -- Well clear of the indices genProgram hands out, so the mutated snippet's
    -- declarations cannot collide with the context's.
    mutantIndex = 9000

-- | Shrink away the surrounding context only. The mutated snippet is the point
-- of the test case, so it is never dropped.
shrinkMutatedProgram :: MutatedProgram -> [MutatedProgram]
shrinkMutatedProgram m =
  [ m {mutatedProgram = p'}
  | mutatedApplied m
  , p' <- mapMaybe keepsMutant (shrinkProgram (mutatedProgram m))
  ]
  where
    mutant = last (programSnippets (mutatedProgram m))
    keepsMutant p
      | not (null (programSnippets p))
      , last (programSnippets p) == mutant =
          Just p
      | otherwise = Nothing

--------------------------------------------------------------------------------
-- Known divergences
--------------------------------------------------------------------------------

-- | An accept/reject decision, recorded for both sides of a divergence.
data Decision
  = Accepts
  | Rejects
  deriving (Eq, Show)

-- | Whether a lint oracle can see this divergence at all.
--
-- The distinction matters because a table that does not record it overclaims:
-- some known divergences are cases where PHP and the library both /accept/ the
-- program and only its meaning differs, which is structurally invisible to a
-- tool whose entire output is an exit status.
data Detectability
  = -- | PHP and the library return different decisions, so the oracle gates it.
    ByVerdict
  | -- | They return the same decision. The text says what could catch it
    -- instead; nothing here does.
    NotByVerdict String
  deriving (Eq, Show)

-- | A construct the valid generator deliberately excludes, recorded as data
-- rather than as a comment above the exclusion.
--
-- Each entry carries the issue it belongs to, a self-contained program
-- exhibiting it, both sides' decisions and its detectability. Entries marked
-- 'ByVerdict' are asserted in both directions: if the library's decision ever
-- matches what is recorded here for PHP, the divergence has been fixed and this
-- table fails, which forces the table and the generator's exclusion to be
-- updated in the same change as the fix.
data KnownDivergence = KnownDivergence
  { divergenceIssue :: Int
  , divergenceName :: String
  , -- | A complete program, small enough to read in a failure message.
    divergenceSource :: Text
  , divergencePHP :: Decision
  , divergenceLibrary :: Decision
  , divergenceDetect :: Detectability
  }

-- | Every construct "Test.Gen.PHPSource" excludes from the valid corpus.
--
-- The exclusions stay in the generator -- a corpus containing them would fail
-- corpus health, which is the premise of every other property -- but they no
-- longer live only as prose. Every decision below was measured against a real
-- interpreter and the library, not assumed.
knownDivergences :: [KnownDivergence]
knownDivergences =
  [ KnownDivergence
      { divergenceIssue = 236
      , divergenceName = "escape sequences in a heredoc body are re-emitted decoded"
      , divergenceSource = "<?php\n$d = <<<TEXT\n  a\\tb\n  TEXT;\n"
      , divergencePHP = Accepts
      , divergenceLibrary = Accepts
      , divergenceDetect =
          NotByVerdict
            "both accept the source and both accept the printed form; the printed form \
            \carries a literal tab where the source carried an escape."
      }
  ]
