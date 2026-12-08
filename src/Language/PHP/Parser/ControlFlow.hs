module Language.PHP.Parser.ControlFlow
  ( ParentStatus (..)
  , withFileScope
  , withClassScope
  , withFunctionScope
  , withMethodScope
  , withLoop
  , deferParentCheck
  , recordLabel
  , recordGoto
  , checkLoopTransfer
  , checkYield
  , checkParentAccess
  , checkFunctionReturnType
  ) where

import Control.Monad (unless, when)
import Control.Monad.State.Strict (gets, modify')
import Data.Foldable (traverse_)
import Data.List (isSuffixOf)
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust)
import qualified Data.Set as Set
import qualified Data.Text as T

import Language.PHP.AST
import Language.PHP.Parser.Lexer (Parser)
import qualified Language.PHP.Parser.Megaparsec as M
import Language.PHP.Parser.State
  ( FlowScope (..), GotoSite (..), ParentStatus (..), ScopeKind (..)
  , flowScope, setFlowScope
  )
import Language.PHP.Span (SourcePos (..), Span (..))

withFileScope :: Parser a -> Parser a
withFileScope = inScope FileScope

withClassScope :: ParentStatus -> Parser a -> Parser a
withClassScope = inNestedScope . ClassScope

withFunctionScope :: Parser a -> Parser a
withFunctionScope = inNestedScope (FunctionScope ParentDeferred)

withMethodScope :: Parser a -> Parser a
withMethodScope body = do
  scope <- gets flowScope
  case scopeKind <$> scope of
    Just (ClassScope parentStatus) -> inScope (FunctionScope parentStatus) body
    _ -> withFunctionScope body

-- PHP defers parent resolution in attributes and parameter defaults.
deferParentCheck :: Parser a -> Parser a
deferParentCheck p = do
  kind <- gets (fmap scopeKind . flowScope)
  case kind of
    Just (FunctionScope ParentAbsent) -> inScope (FunctionScope ParentDeferred) p
    _ -> p

inNestedScope :: ScopeKind -> Parser a -> Parser a
inNestedScope kind p = do
  scope <- gets flowScope
  case scope of
    Nothing -> p
    Just _ -> inScope kind p

inScope :: ScopeKind -> Parser a -> Parser a
inScope kind p = do
  outer <- gets flowScope
  modify' (setFlowScope (Just (FlowScope kind [] Map.empty [])))
  result <- M.observing p
  inner <- gets flowScope
  modify' (setFlowScope outer)
  value <- either M.parseError pure result
  traverse_ resolveGotos inner
  pure value

withLoop :: Parser a -> Parser a
withLoop p = do
  scope <- gets flowScope
  case scope of
    Nothing -> p
    Just outer -> do
      entry <- M.getOffset
      let path = scopeLoops outer
      setScope outer { scopeLoops = entry : path }
      result <- M.observing p
      case result of
        Left err -> setScope outer *> M.parseError err
        Right value -> do
          updateScope (\inner -> inner { scopeLoops = path })
          pure value

setScope :: FlowScope -> Parser ()
setScope = modify' . setFlowScope . Just

updateScope :: (FlowScope -> FlowScope) -> Parser ()
updateScope change = modify' (\st -> setFlowScope (fmap change (flowScope st)) st)

recordLabel :: Ident Span -> Parser ()
recordLabel (Ident sp name) = do
  scope <- gets flowScope
  traverse_ define scope
  where
    define current
      | Map.member name (scopeLabels current) =
          reportAt (offsetOf sp) ("Label '" ++ T.unpack name ++ "' already defined")
      | otherwise = setScope current
          { scopeLabels = Map.insert name (scopeLoops current) (scopeLabels current) }

recordGoto :: Ident Span -> Parser ()
recordGoto label = updateScope $ \scope ->
  scope { scopeGotos = GotoSite label (scopeLoops scope) : scopeGotos scope }

resolveGotos :: FlowScope -> Parser ()
resolveGotos scope = traverse_ resolve (scopeGotos scope)
  where
    resolve (GotoSite (Ident sp name) source) =
      case Map.lookup name (scopeLabels scope) of
        Nothing -> reportAt (offsetOf sp) ("'goto' to undefined label '" ++ T.unpack name ++ "'")
        Just target ->
          -- Paths list the innermost loop first. A jump may leave loops, so
          -- the destination must share an outer part of the source path.
          unless (target `isSuffixOf` source) $
            reportAt (offsetOf sp) "'goto' into loop or switch statement is disallowed"

checkLoopTransfer :: Int -> String -> Maybe (Expr Span) -> Parser ()
checkLoopTransfer offset keyword operand = do
  scope <- gets flowScope
  traverse_ (check . scopeLoops) scope
  where
    quoted = "'" ++ keyword ++ "'"
    check [] = reportAt offset (quoted ++ " not in the 'loop' or 'switch' context")
    check loops = case operand of
      Nothing -> pure ()
      Just (ExprLit _ (LitInt _ level _))
        | level <= 0 -> reportAt offset positiveInteger
        | level > toInteger (length loops) ->
            reportAt offset ("Cannot " ++ quoted ++ " " ++ show level ++ " levels")
        | otherwise -> pure ()
      Just ExprLit {} -> reportAt offset positiveInteger
      Just _ -> reportAt offset (quoted ++ " operator with non-integer operand is no longer supported")
    positiveInteger = quoted ++ " operator accepts only positive integers"

checkYield :: Int -> Parser ()
checkYield offset = do
  kind <- gets (fmap scopeKind . flowScope)
  case kind of
    Nothing -> pure ()
    Just FunctionScope {} -> pure ()
    Just _ -> reportAt offset "The \"yield\" expression can only be used inside a function"

checkParentAccess :: Span -> Parser ()
checkParentAccess sp = do
  kind <- gets (fmap scopeKind . flowScope)
  when (kind == Just (FunctionScope ParentAbsent)) $
    reportAt (offsetOf sp) "Cannot use \"parent\" when current class scope has no parent"

checkFunctionReturnType :: Maybe (Type Span) -> Parser ()
checkFunctionReturnType typ = do
  active <- gets (isJust . flowScope)
  when active (traverse_ check typ)
  where
    check = \case
      SimpleType _ (QualifiedName sp kind [name])
        | kind == NameUnqualified || kind == NameRelative
        , let keyword = T.toLower name
        , keyword `elem` ["self", "parent", "static"] ->
            reportAt (offsetOf sp) ("Cannot use \"" ++ T.unpack keyword ++ "\" when no class scope is active")
      SimpleType {} -> pure ()
      NullableType _ inner -> check inner
      UnionType _ members -> traverse_ check members
      IntersectionType _ members -> traverse_ check members
      DNFType _ members -> traverse_ check members

offsetOf :: Span -> Int
offsetOf = posOffset . spanStart

reportAt :: Int -> String -> Parser ()
reportAt offset message =
  -- Megaparsec discards registered errors when a speculative parse backtracks.
  M.registerParseError (M.FancyError offset (Set.singleton (M.ErrorFail message)))
