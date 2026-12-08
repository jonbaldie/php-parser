{-# LANGUAGE OverloadedStrings #-}

module Language.PHP.Parser.Type
  ( parseType
  , parseReturnType
  , disallowedPropertyType
  , disallowedConstantType
  , isSetParamTypeCompatible
  ) where


import Control.Applicative ((<|>))
import Control.Monad (when)
import Data.Char (isAsciiUpper, toLower)
import Data.Maybe (isNothing, listToMaybe, mapMaybe)
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T
import qualified Language.PHP.Parser.Megaparsec as M

import Language.PHP.AST
import Language.PHP.Span (Span (..), combineSpans)
import Language.PHP.Parser.Lexer
import Language.PHP.Parser.Name (qualifiedNameBody)

-- | Allowed keywords that can be used as unqualified type names.
allowedTypeKeywords :: [Text]
allowedTypeKeywords = ["array", "callable", "static"]

-- | Parse any PHP type (simple, nullable, union, intersection, DNF).
parseType :: Parser (Type Span)
parseType = M.label "type" $ do
  parseUnionOrIntersection

-- | Parse optional return type after colon.
parseReturnType :: Parser (Maybe (Type Span))
parseReturnType = (colon *> (Just <$> parseType)) <|> pure Nothing

-- | Parse atomic type: standalone keyword/name, nullable ?Type, or parenthesized intersection (A&B).
parseAtomicType :: Parser (Type Span)
parseAtomicType = nullableType <|> parenthesizedIntersection <|> simpleType
  where
    nullableType = withSpan $ do
      _ <- symbol "?"
      inner <- simpleType
      case inner of
        SimpleType _ qn -> validateNullable qn
        _ -> pure ()
      pure (\sp -> NullableType sp inner)

    parenthesizedIntersection = parens $ do
      (sp, inner) <- spanned parseIntersectionOnly
      pure (DNFType sp [inner])

    simpleType = withSpan $ do
      qn <- parseTypeName
      pure (\sp -> SimpleType sp qn)

-- | Parse a qualified or unqualified type name (including built-ins).
parseTypeName :: Parser (QualifiedName Span)
parseTypeName = M.try $ withSpan $
  qualifiedNameBody rawIdentifier allowed <* sc
  where
    allowed kind first = T.toLower first /= "var"
      && (kind /= NameUnqualified || not (isKeyword first)
          || T.toLower first `elem` allowedTypeKeywords)

-- | Parse intersection type (A&B&C).
parseIntersectionOnly :: Parser (Type Span)
parseIntersectionOnly = do
  (sp, types) <- spanned $ do
    t1 <- parseAtomicNonParen
    rest <- M.some (symbol "&" *> parseAtomicNonParen)
    let allTypes = t1 : rest
    validateIntersection allTypes
    pure allTypes
  pure (IntersectionType sp types)

-- | Parse a bare type name, the only form allowed as an intersection member.
parseAtomicNonParen :: Parser (Type Span)
parseAtomicNonParen = withSpan $ do
  qn <- parseTypeName
  pure (\sp -> SimpleType sp qn)

-- | Parse an intersection of bare type names or a union of atomic types.
-- A bare @&@ chain is a whole type on its own (@A&B@), not a union member
-- (@A&B|C@); intersections inside unions must be parenthesized as DNF.
parseUnionOrIntersection :: Parser (Type Span)
parseUnionOrIntersection = do
  t1 <- parseAtomicType
  case t1 of
    SimpleType {} -> do
      moreInter <- M.many (M.try (symbol "&" *> parseAtomicNonParen))
      case moreInter of
        [] -> parseUnionTail t1
        rest -> do
          let allTypes = t1 : rest
          validateIntersection allTypes
          let sp = combineSpans (annotation t1) (annotation (last allTypes))
          pure (IntersectionType sp allTypes)
    _ -> parseUnionTail t1

parseUnionTail :: Type Span -> Parser (Type Span)
parseUnionTail t1 = do
  moreUnion <- M.many (symbol "|" *> parseAtomicType)
  case moreUnion of
    [] -> pure t1
    rest -> do
      let allTypes = t1 : rest
      validateUnion allTypes
      let sp = combineSpans (annotation t1) (annotation (last allTypes))
      pure (UnionType sp allTypes)

-- | Canonical, case-insensitive classification of a simple PHP type name
-- for compound and nullable validation.
data TypeAtom
  = AtomStandalone !Text
  | AtomNull
  | AtomBool
  | AtomTrue
  | AtomFalse
  | AtomArray
  | AtomIterable
  | AtomObject
  | AtomScalar !Text
  | AtomStatic
  | AtomClass !NameKind ![Text]
  deriving (Eq, Ord, Show)

classifyTypeName :: QualifiedName a -> TypeAtom
classifyTypeName (QualifiedName _ kind parts) =
  let lowerASCII c = if isAsciiUpper c then toLower c else c
      lower = map (T.map lowerASCII) parts
  in case (kind, lower) of
    (NameUnqualified, ["void"])     -> AtomStandalone "void"
    (NameUnqualified, ["never"])    -> AtomStandalone "never"
    (NameUnqualified, ["mixed"])    -> AtomStandalone "mixed"
    (NameUnqualified, ["null"])     -> AtomNull
    (NameUnqualified, ["bool"])     -> AtomBool
    (NameUnqualified, ["true"])     -> AtomTrue
    (NameUnqualified, ["false"])    -> AtomFalse
    (NameUnqualified, ["array"])    -> AtomArray
    (NameUnqualified, ["iterable"]) -> AtomIterable
    (NameUnqualified, ["object"])   -> AtomObject
    (NameUnqualified, ["int"])      -> AtomScalar "int"
    (NameUnqualified, ["float"])    -> AtomScalar "float"
    (NameUnqualified, ["string"])   -> AtomScalar "string"
    (NameUnqualified, ["callable"]) -> AtomScalar "callable"
    (NameUnqualified, ["static"])   -> AtomStatic
    _                               -> AtomClass kind lower

-- | Normalized union member: either a single type atom or a validated DNF
-- intersection of class atoms.
data UnionMember
  = UnionAtom !TypeAtom
  | UnionDNF !(S.Set TypeAtom)
  deriving (Eq, Ord, Show)

typeError :: String -> Parser a
typeError = M.fancyFailure . S.singleton . M.ErrorFail

validateNullable :: QualifiedName a -> Parser ()
validateNullable qn = case classifyTypeName qn of
  AtomNull -> typeError "null cannot be marked as nullable"
  AtomStandalone name -> typeError ("Type " <> T.unpack name <> " cannot be marked as nullable")
  _ -> pure ()

validateIntersection :: [Type a] -> Parser ()
validateIntersection = go S.empty
  where
    go _ [] = pure ()
    go seen (t : ts) = case t of
      SimpleType _ qn -> case classifyTypeName qn of
        atom@(AtomClass _ _)
          | atom `S.member` seen -> typeError "Duplicate type in intersection type is redundant"
          | otherwise -> go (S.insert atom seen) ts
        _ -> typeError "Only class or interface types may appear in an intersection type"
      _ -> typeError "Only class or interface types may appear in an intersection type"

validateUnion :: [Type a] -> Parser ()
validateUnion types = do
  failIfNullable types
  let members = mapMaybe toUnionMember types
  case listToMaybe (mapMaybe standaloneError members) of
    Just err -> typeError err
    Nothing -> pure ()
  when (UnionAtom AtomTrue `elem` members && UnionAtom AtomFalse `elem` members) $
    typeError "Type contains both true and false, bool must be used instead"
  when (hasRedundantPair members) $
    typeError "Duplicate or redundant type in union type"
  where
    toUnionMember = \case
      SimpleType _ qn -> Just (UnionAtom (classifyTypeName qn))
      DNFType _ [IntersectionType _ ts] ->
        Just (UnionDNF (S.fromList [classifyTypeName qn | SimpleType _ qn <- ts]))
      _ -> Nothing

    standaloneError = \case
      UnionAtom (AtomStandalone name) ->
        Just ("Type " <> T.unpack name <> " can only be used as a standalone type")
      _ -> Nothing

    hasRedundantPair [] = False
    hasRedundantPair (x : xs) =
      any (\y -> subsumes x y || subsumes y x) xs || hasRedundantPair xs

    traversableFQ = AtomClass NameFullyQualified ["traversable"]

    subsumes a b
      | a == b = True
      | otherwise = case (a, b) of
          (UnionAtom AtomBool, UnionAtom AtomTrue) -> True
          (UnionAtom AtomBool, UnionAtom AtomFalse) -> True
          (UnionAtom AtomIterable, UnionAtom AtomArray) -> True
          (UnionAtom AtomIterable, UnionAtom atom) -> atom == traversableFQ
          (UnionAtom AtomIterable, UnionDNF s) -> traversableFQ `S.member` s
          (UnionAtom AtomObject, UnionAtom (AtomClass _ _)) -> True
          (UnionAtom AtomObject, UnionAtom AtomStatic) -> True
          (UnionAtom AtomObject, UnionDNF _) -> True
          (UnionAtom c@(AtomClass _ _), UnionDNF s) -> c `S.member` s
          (UnionDNF s1, UnionDNF s2) -> s1 `S.isSubsetOf` s2
          _ -> False

-- | The nullable shorthand (?Type) is only valid as a standalone type; it
-- cannot be combined with union or intersection members.
failIfNullable :: [Type a] -> Parser ()
failIfNullable types
  | any isNullableType types = M.label "type" M.empty
  | otherwise = pure ()
  where
    isNullableType = \case
      NullableType {} -> True
      _ -> False

-- | Check whether a type contains void, never, callable, or static, which are
-- forbidden as property and promoted parameter types in PHP. Rejecting
-- @static@ also keeps @var static $x;@ from reading as a @static@-typed
-- property (Issue #341).
disallowedPropertyType :: Type a -> Maybe Text
disallowedPropertyType = disallowedTypeAmong ["void", "never", "callable", "static"]

-- | Check whether a type contains void, never, or callable, which PHP forbids
-- as class, interface, trait, and enum constant types (Issue #342). Unlike
-- properties, constants may be typed @static@.
disallowedConstantType :: Type a -> Maybe Text
disallowedConstantType = disallowedTypeAmong ["void", "never", "callable"]

-- | First unqualified simple type, anywhere in the type, whose lowercased
-- name is in the given list.
disallowedTypeAmong :: [Text] -> Type a -> Maybe Text
disallowedTypeAmong names = go
  where
    go = \case
      SimpleType _ (QualifiedName _ _ parts) ->
        case parts of
          [name] | T.toLower name `elem` names -> Just (T.toLower name)
          _ -> Nothing
      NullableType _ inner -> go inner
      UnionType _ ts -> foldr (<|>) Nothing (map go ts)
      IntersectionType _ ts -> foldr (<|>) Nothing (map go ts)
      DNFType _ ts -> foldr (<|>) Nothing (map go ts)

data HookAtom = HookKnown !TypeAtom | HookClass | HookTraversable
  deriving (Eq)

-- | Whether a @set@ hook parameter type is compatible with (contravariant to)
-- its property type under PHP 8.4/8.5 compile-time rules.
--
-- An untyped property requires an untyped parameter and a typed property
-- requires a typed parameter. Class-to-class and class-to-callable relations
-- are permitted conservatively because inheritance and @__invoke@ are unknown
-- at parse time (and PHP 8.5 allows class-to-callable).
isSetParamTypeCompatible :: Maybe (Type a) -> Maybe (Type a) -> Bool
isSetParamTypeCompatible Nothing Nothing = True
isSetParamTypeCompatible Nothing (Just _) = False
isSetParamTypeCompatible (Just _) Nothing = False
isSetParamTypeCompatible (Just propT) (Just paramT) =
  isNothing (disallowedTypeAmong ["void", "never", "static"] paramT)
    && all (\p -> any (atomCoveredBy p) paramAtoms) propAtoms
  where
    propAtoms = normTypeAtoms propT
    paramAtoms = normTypeAtoms paramT

normTypeAtoms :: Type a -> [HookAtom]
normTypeAtoms = \case
  NullableType _ inner -> HookKnown AtomNull : normTypeAtoms inner
  UnionType _ ts -> concatMap normTypeAtoms ts
  DNFType _ ts -> concatMap normTypeAtoms ts
  IntersectionType _ _ -> [HookClass]
  SimpleType _ name -> case classifyTypeName name of
    AtomIterable -> [HookKnown AtomArray, HookTraversable]
    AtomClass NameFullyQualified ["traversable"] -> [HookTraversable]
    AtomClass {} -> [HookClass]
    atom -> [HookKnown atom]

atomCoveredBy :: HookAtom -> HookAtom -> Bool
atomCoveredBy _ (HookKnown (AtomStandalone "mixed")) = True
atomCoveredBy (HookKnown AtomFalse) (HookKnown AtomBool) = True
atomCoveredBy (HookKnown AtomTrue) (HookKnown AtomBool) = True
atomCoveredBy HookClass (HookKnown AtomObject) = True
atomCoveredBy HookClass (HookKnown (AtomScalar "callable")) = True
atomCoveredBy HookTraversable (HookKnown AtomObject) = True
atomCoveredBy HookTraversable HookClass = True
atomCoveredBy HookClass HookTraversable = True
atomCoveredBy a b = a == b

