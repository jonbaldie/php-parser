{-# LANGUAGE OverloadedStrings #-}

module Language.PHP.Parser.Internal
  ( Grammar (..)
  , parseExprWithGrammar
  , parseAttributesWith
  , parseAttributeGroupWith
  , parseAttributeWith
  , parseArgWith
  , parseArgList
  , parseCallArgsWith
  , parseParamList
  , parseMatchArmWith
  , parseArrayItemWith
  , parseLiteralWith
  , hasEmptyDestructure
  , isAssignable
  , isWritable
  , isReferenceable
  , isDereferenceable
  , isStaticTargetAssignable
  , isDestructure
  , hasNullsafe
  , toClassTarget
  , parseClassName
  , isPromotedParam
  , findPromotedPropertyCollision
  ) where

import Control.Applicative ((<|>), optional)
import Control.Monad (guard, join, void, when)
import qualified Data.List as List
import Data.Maybe (isJust, isNothing)
import Data.Traversable (mapAccumL)
import qualified Data.Set as S
import qualified Data.Text as T
import qualified Language.PHP.Parser.Megaparsec as M
import qualified Text.Megaparsec.Char as C
import Language.PHP.AST
import Language.PHP.Span (Span, combineSpans, spanStart)
import Language.PHP.Parser.Lexer
import qualified Language.PHP.Parser.ControlFlow as Flow
import Language.PHP.Parser.Type (parseReturnType)

-- | Recursive grammar knot containing parsers for constructs embedded in expressions.
data Grammar = Grammar
  { gBody   :: Parser [Stmt Span]
  , gMember :: Bool -> Parser (ClassMember Span)
  , gParam  :: Parser (Param Span)
  }

-- | Which unparenthesized ternary forms are available in the current branch.
-- PHP permits nesting in the middle operand, and permits chains of short
-- ternaries, but a false branch cannot contain an unparenthesized ternary.
data TernaryMode
  = FullTernary
  | ShortTernary
  | NoTernary

-- | Replace an expression's root annotation. Every constructor holds it as
-- its first field, so it is the first element the derived traversal visits.
setAnnotation :: a -> Expr a -> Expr a
setAnnotation root = snd . mapAccumL visit AwaitingRoot
  where
    visit AwaitingRoot _ = (RootVisited, root)
    visit RootVisited a = (RootVisited, a)

data RootVisit = AwaitingRoot | RootVisited

-- | Check whether an expression is an empty destructuring pattern or contains
-- an empty destructuring pattern at any nested level.
hasEmptyDestructure :: Expr a -> Bool
hasEmptyDestructure = \case
  ExprArray _ items -> isEmptyDestructItems items
  ExprList _ items  -> isEmptyDestructItems items
  _                 -> False

-- | Check whether a list of destructuring items is empty or contains an empty destructure.
isEmptyDestructItems :: [ArrayItem a] -> Bool
isEmptyDestructItems items = not (any isNonEmptyItem items) || any itemHasEmpty items
  where
    isNonEmptyItem = \case
      ArrayItem {}      -> True
      ArrayItemEmpty {} -> False
    itemHasEmpty = \case
      ArrayItem _ _ val _ _ -> hasEmptyDestructure val
      ArrayItemEmpty {}     -> False

-- | Whether an expression denotes a PHP @variable@, the only kind of source a
-- by-reference assignment can bind to.  PHP cannot take a reference to any
-- part of a nullsafe chain (@$x = &$a?->b->c@), so such chains are excluded.
isReferenceable :: Expr a -> Bool
isReferenceable e = not (hasNullsafe e) && case e of
  ExprVar {}                   -> True
  ExprArrayAccess {}           -> True
  ExprPropertyFetch {}         -> True
  ExprStaticPropertyFetch {}   -> True
  ExprCall {}                  -> True
  ExprMethodCall {}            -> True
  ExprStaticCall {}            -> True
  _                            -> False

-- | Whether an expression can be written to by an assignment.
--
-- Destructuring targets are expressions in the AST, but only their writable
-- items can appear on the left-hand side.  Array spreads are values rather
-- than assignment targets, so they are excluded even when their operand is a
-- variable.
isAssignable :: Expr a -> Bool
isAssignable = \case
  ExprArray _ items            -> all isAssignableItem items
  ExprList _ items             -> all isAssignableItem items
  e                            -> isWritable e
  where
    isAssignableItem = \case
      ArrayItem _ _ value isSpread _ -> not isSpread && isAssignable value
      ArrayItemEmpty {}              -> True

-- | Whether an expression is a single writable variable: a target for
-- @unset@, @++@/@--@, a by-reference array item or a foreach key.
--
-- PHP rejects any nullsafe operator in the chain of a write target
-- (@unset($a?->b->c)@, @$a?->b[0]++@), which @isDereferenceable@ enforces
-- for every base below the outermost access.
isWritable :: Expr a -> Bool
isWritable = \case
  ExprVar {}                         -> True
  ExprArrayAccess _ base _           -> isDereferenceable base
  ExprPropertyFetch _ base _         -> isDereferenceable base
  ExprStaticPropertyFetch _ target _ -> isStaticTargetAssignable target
  _                                  -> False

-- | Whether an expression can be dereferenced as the base of a writable
-- array access or property fetch.  Calls produce dereferenceable values, but
-- temporary expressions and nullsafe accesses do not.
isDereferenceable :: Expr a -> Bool
isDereferenceable = \case
  ExprVar {}                         -> True
  ExprArrayAccess _ base _           -> isDereferenceable base
  ExprPropertyFetch _ base _         -> isDereferenceable base
  ExprStaticPropertyFetch _ target _ -> isStaticTargetAssignable target
  ExprCall {}                        -> True
  ExprMethodCall _ base _ _          -> not (hasNullsafe base)
  ExprStaticCall _ target _ _        -> isStaticTargetAssignable target
  _                                  -> False

isStaticTargetAssignable :: ClassTarget a -> Bool
isStaticTargetAssignable = \case
  ClassTargetName {} -> True
  ClassTargetExpr e  -> not (hasNullsafe e)

-- | Whether an expression is a destructuring target rather than a single
-- writable expression.
isDestructure :: Expr a -> Bool
isDestructure = \case
  ExprArray {} -> True
  ExprList {}  -> True
  _            -> False

-- | Whether an expression receiver chain contains a nullsafe operator (@?->@).
--
-- In PHP, first-class callable creation (@(...)@) cannot be combined with the
-- nullsafe operator, either directly (@$obj?->method(...)@) or anywhere in the
-- receiver chain of a method call (@$obj?->prop->method(...)@,
-- @$obj?->m()->method(...)@, @$obj?->arr[0]->method(...)@).
-- The same chains cannot be written to or referenced.  A static access whose
-- class is a nullsafe chain (@$obj?->cls::m()@) continues that chain.
hasNullsafe :: Expr a -> Bool
hasNullsafe = \case
  ExprNullsafePropertyFetch {} -> True
  ExprNullsafeMethodCall {}    -> True
  ExprPropertyFetch _ base _   -> hasNullsafe base
  ExprMethodCall _ base _ _    -> hasNullsafe base
  ExprArrayAccess _ base _     -> hasNullsafe base
  ExprStaticPropertyFetch _ target _ -> hasNullsafeClassTarget target
  ExprStaticCall _ target _ _  -> hasNullsafeClassTarget target
  _                            -> False
  where
    hasNullsafeClassTarget = \case
      ClassTargetName {} -> False
      ClassTargetExpr e  -> hasNullsafe e

-- | Parse an expression with a grammar knot supplying statement, member, and parameter parsers.
parseExprWithGrammar :: Grammar -> Parser (Expr Span)
parseExprWithGrammar grammar = parseExprRec
  where
    parseExprRec = parseLogicalOr

    parseLogicalOr = parseBinaryLeft parseLogicalXor [ (keyword "or", OpLogicalOr) ]
    parseLogicalXor = parseBinaryLeft parseLogicalAnd [ (keyword "xor", OpLogicalXor) ]
    parseLogicalAnd = parseBinaryLeft parseAssignment [ (keyword "and", OpLogicalAnd) ]

    parseAssignment = parseAssignmentWith FullTernary
    parseAssignmentShortOnly = parseAssignmentWith ShortTernary
    parseAssignmentNoTernary = parseAssignmentWith NoTernary

    parseAssignmentWith mode =
      parseKeywordOperandWith pAssignment
      <|> do
        lhs <- parseTernaryWith mode
        parseAssignmentRest lhs <|> pure lhs
      where
        pAssignment = parseAssignmentWith mode

    -- An assignment starts a complete RHS expression, even when its target
    -- occurs in a ternary branch that forbids another unparenthesized ternary.
    parseAssignmentRest target = do
      op <- parseAssignOp
      when (not (isAssignable target)) $
        fail "Cannot assign to non-assignable expression"
      when (hasEmptyDestructure target) $
        fail "Cannot use empty list"
      case op of
        Nothing -> assignRefRest target <|> assignValueRest Nothing target
        Just _  -> do
          when (isDestructure target) $
            fail "Cannot use destructuring with compound assignment"
          assignValueRest op target
      where
        -- By-reference assignment. The ampersand belongs to the operator, not
        -- to the source expression, so @$a =& $b@ and @$a = &$b@ differ only in
        -- trivia and share this production (Issue #138).
        assignRefRest lhs = do
          when (hasEmptyDestructure lhs) $
            fail "Cannot use empty list"
          _ <- symbol "&"
          when (isDestructure lhs) $
            fail "Cannot use destructuring with by-reference assignment"
          rhs <- parseReferenceSource
          let sp = combineSpans (annotation lhs) (annotation rhs)
          pure (ExprAssignRef sp lhs rhs)

        assignValueRest op lhs = do
          when (hasEmptyDestructure lhs) $
            fail "Cannot use empty list"
          rhs <- parseAssignment
          let sp = combineSpans (annotation lhs) (annotation rhs)
          pure (ExprAssign sp op lhs rhs)

        -- Validate the complete RHS, not just its first postfix expression:
        -- $a =& $b + 1 must not escape as ($a =& $b) + 1 when nested
        -- inside another operator's operand.
        parseReferenceSource = do
          rhs <- parseAssignment
          guard (isReferenceable rhs)
          pure rhs

        parseAssignOp =
          (Nothing <$ lexeme (M.try (C.char '=' <* M.notFollowedBy (C.char '=' <|> C.char '>'))))
          <|> (Just OpAdd <$ symbol "+=")
          <|> (Just OpSub <$ symbol "-=")
          <|> (Just OpMul <$ symbol "*=")
          <|> (Just OpPow <$ symbol "**=")
          <|> (Just OpDiv <$ symbol "/=")
          <|> (Just OpMod <$ symbol "%=")
          <|> (Just OpConcat <$ symbol ".=")
          <|> (Just OpBitAnd <$ symbol "&=")
          <|> (Just OpBitOr <$ symbol "|=")
          <|> (Just OpBitXor <$ symbol "^=")
          <|> (Just OpShiftLeft <$ symbol "<<=")
          <|> (Just OpShiftRight <$ symbol ">>=")
          <|> (Just OpCoalesce <$ symbol "??=")

    -- These low-precedence expressions may also start a tighter operator's
    -- operand. Their arguments retain the enclosing assignment/ternary mode.
    parseKeywordOperandWith pAssignment =
      parseYieldWith pAssignment
      <|> parseThrowWith pAssignment
      <|> parseIncludeWith pAssignment
      <|> parsePrintWith pAssignment

    parseYieldWith pAssignment = withSpan $ do
      offset <- M.getOffset
      _ <- keyword "yield"
      Flow.checkYield offset
      isFrom <- (True <$ keyword "from") <|> pure False
      if isFrom
        then do
          expr <- pAssignment
          pure (\sp -> ExprYieldFrom sp expr)
        else do
          mKeyOrVal <- optional pAssignment
          case mKeyOrVal of
            Nothing -> pure (\sp -> ExprYield sp Nothing Nothing)
            Just kOrV -> do
              isArrow <- (True <$ symbol "=>") <|> pure False
              if isArrow
                then do
                  val <- pAssignment
                  pure (\sp -> ExprYield sp (Just kOrV) (Just val))
                else pure (\sp -> ExprYield sp Nothing (Just kOrV))

    parseThrowWith pAssignment = withSpan $ do
      _ <- keyword "throw"
      expr <- pAssignment
      pure (\sp -> ExprThrow sp expr)

    parseIncludeWith pAssignment = withSpan $ do
      incType <- parseIncludeType
      expr <- pAssignment
      pure (\sp -> ExprInclude sp incType expr)

    parsePrintWith pAssignment = withSpan $ do
      _ <- keyword "print"
      expr <- pAssignment
      pure (\sp -> ExprPrint sp expr)

    parseIncludeType =
      (IncIncludeOnce <$ keyword "include_once")
      <|> (IncInclude <$ keyword "include")
      <|> (IncRequireOnce <$ keyword "require_once")
      <|> (IncRequire <$ keyword "require")

    parseTernaryWith mode = case mode of
      NoTernary -> parseCoalesceWith NoTernary
      ShortTernary -> do
        cond <- parseCoalesceWith ShortTernary
        parseShortTernaryRest cond <|> pure cond
      FullTernary -> do
        cond <- parseCoalesceWith FullTernary
        parseFullTernaryRest cond <|> pure cond
      where
        parseShortTernaryRest cond = do
          _ <- M.try $ do
            _ <- parseTernaryQuestion
            symbol ":"
          fBranch <- parseAssignmentShortOnly
          let sp = combineSpans (annotation cond) (annotation fBranch)
          pure (ExprTernary sp cond Nothing fBranch)

        parseFullTernaryRest cond = do
          _ <- parseTernaryQuestion
          isShort <- (True <$ symbol ":") <|> pure False
          if isShort
            then do
              fBranch <- parseAssignmentShortOnly
              let sp = combineSpans (annotation cond) (annotation fBranch)
              pure (ExprTernary sp cond Nothing fBranch)
            else do
              tBranch <- parseExprRec
              _ <- symbol ":"
              fBranch <- parseAssignmentNoTernary
              let sp = combineSpans (annotation cond) (annotation fBranch)
              pure (ExprTernary sp cond (Just tBranch) fBranch)

        parseTernaryQuestion =
          lexeme (M.try (C.char '?' <* M.notFollowedBy (C.char '?' <|> C.char '>')))

    parseCoalesceWith mode = do
      lhs <- parseBoolOr
      parseCoalesceRest lhs <|> pure lhs
      where
        parseCoalesceRest lhs = do
          _ <- lexeme (M.try (C.string "??" <* M.notFollowedBy (C.char '=')))
          rhs <- parseKeywordOperandWith (parseAssignmentWith mode)
                 <|> parseAssignmentOperand (parseCoalesceWith mode)
          let sp = combineSpans (annotation lhs) (annotation rhs)
          pure (ExprNullCoalesce sp lhs rhs)

    parseBoolOr = parseBinaryLeft parseBoolAnd [ (void (symbol "||"), OpBoolOr) ]
    parseBoolAnd = parseBinaryLeft parseBitOr [ (void (symbol "&&"), OpBoolAnd) ]
    parseBitOr = parseBinaryLeft parseBitXor [ (void (lexeme (M.try (C.char '|' <* M.notFollowedBy (C.char '|' <|> C.char '>' <|> C.char '=')))), OpBitOr) ]
    parseBitXor = parseBinaryLeft parseBitAnd [ (void (lexeme (M.try (C.char '^' <* M.notFollowedBy (C.char '=')))), OpBitXor) ]
    parseBitAnd = parseBinaryLeft parseEquality [ (void (lexeme (M.try (C.char '&' <* M.notFollowedBy (C.char '&' <|> C.char '=')))), OpBitAnd) ]

    parseEquality = parseBinaryLeft parseComparison
      [ (void (symbol "==="), OpIdentical)
      , (void (symbol "!=="), OpNotIdentical)
      , (void (symbol "=="), OpEq)
      , (void (symbol "!="), OpNotEq)
      , (void (symbol "<>"), OpNotEq)
      ]

    parseComparison = parseBinaryLeft parsePipe
      [ (void (symbol "<=>"), OpSpaceship)
      , (void (symbol "<="), OpLte)
      , (void (symbol ">="), OpGte)
      , (void (lexeme (M.try (C.char '<' <* M.notFollowedBy (C.char '<' <|> C.char '=' <|> C.char '>')))), OpLt)
      , (void (lexeme (M.try (C.char '>' <* M.notFollowedBy (C.char '>' <|> C.char '=')))), OpGt)
      ]

    parsePipe = parseBinaryLeft parseConcat [ (void (symbol "|>"), OpPipe) ]

    -- Since PHP 8.0, "." sits on its own precedence level, below "<<"/">>"
    -- and above comparison operators (RFC: Change the precedence of the
    -- concatenation operator), so "a" . 1 + 2 parses as "a" . (1 + 2).
    parseConcat = parseBinaryLeft parseShift
      [ (void (lexeme (M.try (C.char '.' <* M.notFollowedBy (C.char '.' <|> C.char '=' <|> C.digitChar)))), OpConcat)
      ]

    parseShift = parseBinaryLeft parseAddSub
      [ (void (lexeme (M.try (C.string "<<" <* M.notFollowedBy (C.char '=')))), OpShiftLeft)
      , (void (lexeme (M.try (C.string ">>" <* M.notFollowedBy (C.char '=')))), OpShiftRight)
      ]

    parseAddSub = parseBinaryLeft parseMulDivMod
      [ (void (lexeme (M.try (C.char '+' <* M.notFollowedBy (C.char '+' <|> C.char '=')))), OpAdd)
      , (void (lexeme (M.try (C.char '-' <* M.notFollowedBy (C.char '-' <|> C.char '>' <|> C.char '=')))), OpSub)
      ]

    -- @instanceof@ binds below unary operators and exponentiation, but above
    -- multiplicative, additive, shift, pipe, and comparison operators. Its
    -- right operand is a class name reference, which cannot absorb a
    -- following "**": PHP reads @$x instanceof A ** 2@ as
    -- @($x instanceof A) ** 2@ (Issue #393).
    parseInstanceof = parseExponentiation >>= parseInstanceofRest
      where
        parseInstanceofRest lhs = (do
          _ <- keyword "instanceof"
          rhs <- parseClassNameReference
          let sp = combineSpans (annotation lhs) (annotation rhs)
          parsePowRest (ExprBinary sp OpInstanceof lhs rhs) >>= parseInstanceofRest)
          <|> pure lhs

    parseMulDivMod = parseBinaryLeft parseInstanceof
      [ (void (lexeme (M.try (C.char '*' <* M.notFollowedBy (C.char '*' <|> C.char '=')))), OpMul)
      , (void (lexeme (M.try (C.char '/' <* M.notFollowedBy (C.char '/' <|> C.char '*' <|> C.char '=')))), OpDiv)
      , (void (lexeme (M.try (C.char '%' <* M.notFollowedBy (C.char '=')))), OpMod)
      ]

    parseExponentiation = parseUnary >>= parsePowRest

    parsePowRest lhs = (do
      _ <- lexeme (M.try (C.string "**" <* M.notFollowedBy (C.char '=')))
      rhs <- parseOperand parseExponentiation
      let sp = combineSpans (annotation lhs) (annotation rhs)
      pure (ExprBinary sp OpPow lhs rhs)) <|> pure lhs

    -- Keyword expressions consume a complete assignment-level argument even
    -- in tighter operands (Issues #370, #389). Keep them out of parseUnary:
    -- instanceof and ++/-- require restricted operands.
    parseOperand next = parseKeywordOperandWith parseAssignment <|> parseAssignmentOperand next

    -- PHP can shift an assignment after a variable in a tighter operator's
    -- operand: $a && $b = 1 means $a && ($b = 1). The assignment RHS still
    -- consumes a full assignment expression, rather than the operand's level.
    parseAssignmentOperand next = do
      operand <- next
      if isAssignable operand
        then parseAssignmentRest operand <|> pure operand
        else pure operand

    parseUnary = parseClone <|> parseIncDec <|> parsePrefix <|> parseCast <|> parseShellExec <|> parsePostfix
      where
        -- A backtick command is not dereferencable, so no postfix operator
        -- may follow it: PHP rejects @`ls`[0]@ and @`ls`()@.
        parseShellExec = withSpan $ do
          parts <- shellExecParts parseExprRec
          pure (\sp -> ExprShellExec sp parts)

        -- Prefix ++/-- take a variable, so they bind tighter than "**".
        -- PHP's grammar gives @++@ and @--@ a greedy token before parsing the
        -- target, so a literal after the token is rejected (and @---1@ cannot
        -- fall back to unary minus).
        parseIncDec = withSpan $ do
          op <- (OpPreInc <$ symbol "++") <|> (OpPreDec <$ symbol "--")
          operand <- parsePostfix
          guard (isWritable operand)
          pure (\sp -> ExprUnary sp op operand)

        -- The remaining prefix operators bind looser than "**", so "-2 ** 2"
        -- is "-(2 ** 2)"; their operand is parsed at exponentiation level.
        parsePrefix = withSpan $ do
          op <- (OpBoolNot <$ symbol "!")
                <|> (OpBitNot <$ symbol "~")
                <|> (OpUnaryPlus <$ symbol "+")
                <|> (OpUnaryMinus <$ symbol "-")
                <|> (OpErrorSuppress <$ symbol "@")
          operand <- parseOperand parseExponentiation
          pure (\sp -> ExprUnary sp op operand)

    -- Casts likewise bind looser than "**".
    parseCast = withSpan $ M.try $ do
      _ <- symbol "("
      castType <- parseCastType
      _ <- symbol ")"
      operand <- parseOperand parseExponentiation
      pure (\sp -> ExprCast sp castType operand)
      where
        parseCastType =
          (CastInt <$ (keyword "int" <|> keyword "integer"))
          <|> (CastFloat <$ (keyword "float" <|> keyword "double"))
          <|> (CastString <$ (keyword "string" <|> keyword "binary"))
          <|> (CastBool <$ (keyword "bool" <|> keyword "boolean"))
          <|> (CastArray <$ keyword "array")
          <|> (CastObject <$ keyword "object")

    -- @clone(@ opens either a PHP 8.5 clone-with argument list or a
    -- parenthesized operand. Parse the first expression once and let the
    -- following comma or closing parenthesis decide; trying clone-with and
    -- then reparsing as an operand doubles the work per nested @clone(@
    -- layer (Issue #410). A cast is the one other operand that starts with
    -- @(@, so it is tried first.
    parseClone = withSpan $ do
      _ <- keyword "clone"
      cloneCast <|> cloneParenthesized <|> cloneOperand
      where
        cloneCast = do
          obj <- parseCast
          pure (\sp -> ExprClone sp obj Nothing)

        cloneParenthesized = do
          (parenSp, inner) <- spanned $ parens $ do
            obj <- parseExprRec
            (Left . (,) obj <$> (comma *> optional parseCloneWithPayload <* optional comma))
              <|> pure (Right obj)
          case inner of
            Left (obj, mPayload) -> pure (\sp -> ExprClone sp obj mPayload)
            -- Same as 'parseParenthesized', then the operand's postfix
            -- chain and assignment, as 'cloneOperand' would parse them.
            Right expr -> do
              moveTrivia (annotation expr) parenSp
              obj <- parseAssignmentOperand (chainPostfix (setAnnotation parenSp expr))
              pure (\sp -> ExprClone sp obj Nothing)

        cloneOperand = do
          obj <- parseOperand parseUnary
          pure (\sp -> ExprClone sp obj Nothing)

        parseCloneWithPayload = do
          _ <- optional (M.try (keyword "withProperties" *> colon))
          parseExprRec

    -- A @match@ expression is not dereferenceable in PHP: @match (...) { }[0]@
    -- and @match (...) { }->m()@ are syntax errors, so it sits outside the
    -- postfix chain. Parenthesizing it re-enters through 'parsePrimary'
    -- (Issue #346).
    parsePostfix =
      parseMatch
      <|> (parsePrimary >>= chainPostfix)

    chainPostfix base = do
      mNext <- optional (parseOnePostfix base)
      case mNext of
        Nothing -> pure base
        Just next -> chainPostfix next

    parseOnePostfix base =
      parsePostInc
      <|> parsePostDec
      <|> parseMethodOrProp
      <|> parseNullsafeMethodOrProp
      <|> parseStaticAccess
      <|> parseArrayAccess
      <|> parseCall
      where
        parsePostInc = do
          (spEnd, _) <- spanned (symbol "++")
          requireWritable
          pure (ExprUnary (combineSpans (annotation base) spEnd) OpPostInc base)

        parsePostDec = do
          (spEnd, _) <- spanned (symbol "--")
          requireWritable
          pure (ExprUnary (combineSpans (annotation base) spEnd) OpPostDec base)

        -- Checked after the operator is consumed, so @1--1@ stays an error
        -- rather than backtracking into a subtraction.
        requireWritable =
          when (not (isWritable base)) $
            fail "Cannot increment or decrement a non-writable expression"

        parseMethodOrProp = do
          _ <- symbol "->"
          (nameSp, name) <- spanned parseMemberName
          mArgs <- optional (spanned (parseCallArgsWith parseExprRec))
          let sp = combineSpans (annotation base) (maybe nameSp fst mArgs)
          case mArgs of
            Nothing -> pure (ExprPropertyFetch sp base name)
            Just (_, FirstClassCallable)
              | hasNullsafe base -> fail "Cannot combine nullsafe operator with Closure creation"
              | otherwise        -> pure (ExprMethodCall sp base name FirstClassCallable)
            Just (_, args) -> pure (ExprMethodCall sp base name args)

        parseNullsafeMethodOrProp = do
          _ <- symbol "?->"
          (nameSp, name) <- spanned parseMemberName
          mArgs <- optional (spanned (parseCallArgsWith parseExprRec))
          let sp = combineSpans (annotation base) (maybe nameSp fst mArgs)
          case mArgs of
            Nothing -> pure (ExprNullsafePropertyFetch sp base name)
            Just (_, FirstClassCallable) -> fail "Cannot combine nullsafe operator with Closure creation"
            Just (_, args) -> pure (ExprNullsafeMethodCall sp base name args)

        parseStaticAccess = do
          _ <- doubleColon
          (targetSp, target) <- spanned parseStaticTarget
          classTarget <- staticAccessTarget base
          case target of
            Left varName -> do
              mArgs <- optional (spanned (parseCallArgsWith parseExprRec))
              let sp = combineSpans (annotation base) (maybe targetSp fst mArgs)
              case mArgs of
                Nothing -> pure (ExprStaticPropertyFetch sp classTarget varName)
                Just (_, args) ->
                  let varExpr = ExprVar (annotation varName)
                                  (SimpleVar (annotation varName) varName)
                  in pure (ExprStaticCall sp classTarget (MemberExpr varExpr) args)
            Right constOrMethod -> do
              mArgs <- optional (spanned (parseCallArgsWith parseExprRec))
              let sp = combineSpans (annotation base) (maybe targetSp fst mArgs)
              case mArgs of
                Nothing -> pure (ExprClassConstFetch sp classTarget constOrMethod)
                Just (_, args) ->
                  let member = case constOrMethod of
                        ConstNameIdent id' -> MemberIdent id'
                        ConstNameDynamic e -> MemberExpr e
                  in pure (ExprStaticCall sp classTarget member args)

        parseArrayAccess = do
          _ <- symbol "["
          mIdx <- optional parseExprRec
          (spEnd, _) <- spanned (symbol "]")
          let sp = combineSpans (annotation base) spEnd
          pure (ExprArrayAccess sp base mIdx)

        parseCall = do
          (spEnd, args) <- spanned (parseCallArgsWith parseExprRec)
          let sp = combineSpans (annotation base) spEnd
          pure (ExprCall sp base args)

    parseStaticTarget =
      (Left <$> variableName)
      <|> (Right <$> parseClassConstName)

    parseClassConstName =
      dynamicConst
      <|> (ConstNameIdent <$> parseAnyIdent)
      where
        dynamicConst = braces $ do
          expr <- parseExprRec
          pure (ConstNameDynamic expr)

        parseAnyIdent = withSpan $ do
          tok <- rawIdentifier
          _ <- sc
          pure (\sp -> Ident sp tok)

    parseMemberName =
      (MemberExpr <$> braces parseExprRec)
      <|> (MemberExpr <$> parseVariableExpr)
      <|> (MemberIdent <$> parseAnyIdent)
      where
        parseAnyIdent = withSpan $ do
          tok <- rawIdentifier
          _ <- sc
          pure (\sp -> Ident sp tok)

    parsePrimary =
      parseNew
      <|> parseArrowFunction
      <|> parseClosure
      <|> parseArrayLit
      <|> parseListLit
      <|> parseVariableExpr
      <|> parseLiteralExpr
      <|> parseIsset
      <|> parseEmpty
      <|> parseEval
      <|> parseExit
      <|> parseConstFetch
      <|> parseReadonlyCallBase
      <|> parseParenthesized

    -- The AST has no parenthesis node, so the inner expression takes the
    -- parentheses' span; operators and postfixes around it then cover them
    -- too (Issue #395). Its leading trivia moves with it.
    parseParenthesized = do
      (sp, expr) <- spanned (parens parseExprRec)
      moveTrivia (annotation expr) sp
      pure (setAnnotation sp expr)

    parseIsset = withSpan $ do
      keyword_ "isset"
      args <- parens (parseExprRec `M.sepEndBy1` comma)
      pure (\sp -> ExprIsset sp args)

    parseEmpty = withSpan $ do
      keyword_ "empty"
      expr <- parens parseExprRec
      pure (\sp -> ExprEmpty sp expr)

    parseEval = withSpan $ do
      keyword_ "eval"
      expr <- parens parseExprRec
      pure (\sp -> ExprEval sp expr)

    -- @exit@ and @die@ take an optional parenthesized status, so @exit@ and
    -- @exit()@ are the same statusless construct. In PHP 8.4+, they can also
    -- form first-class callables via @exit(...)@ and @die(...)@ (Issue #322).
    parseExit = withSpan $ do
      (spKind, kind) <- spanned ((ExitExit <$ keyword "exit") <|> (ExitDie <$ keyword "die"))
      let parseCallable = parens (symbol "..." <* lookAhead (symbol ")"))
      mCallable <- optional (M.try parseCallable)
      case mCallable of
        Just _ -> pure (\sp -> ExprCall sp (ExprExit spKind kind Nothing) FirstClassCallable)
        Nothing -> do
          mStatus <- optional (parens (optional parseExprRec))
          pure (\sp -> ExprExit sp kind (join mStatus))

    parseConstFetch = withSpan $ M.try $ do
      qn <- parseClassName
      case qn of
        QualifiedName _ NameUnqualified [name] | T.toLower name == "static" ->
          void (lookAhead (symbol "::"))
        _ -> pure ()
      pure (\sp -> ExprConstFetch sp qn)

    -- PHP permits @readonly@ as a direct function call target when followed by @(@.
    parseReadonlyCallBase = withSpan $ M.try $ do
      qn <- withSpan $ do
        tok <- keyword "readonly"
        pure (\sp -> QualifiedName sp NameUnqualified [tok])
      _ <- lookAhead (symbol "(")
      pure (\sp -> ExprConstFetch sp qn)

    parseNew = withSpan $ M.try $ do
      keyword_ "new"
      attrs <- parseAttributesWith parseExprRec
      isReadonlyAnon <- (True <$ M.try (keyword "readonly" *> keyword "class")) <|> pure False
      isAnon <- if isReadonlyAnon then pure True else (True <$ keyword "class") <|> pure False
      if isAnon
        then do
          let modif = ClassModifier False False isReadonlyAnon
          mArgs <- optional (parens (parseArgList (parseArgWith parseExprRec)))
          let args = maybe [] id mArgs
          mExtends <- optional (keyword "extends" *> qualifiedName)
          impls <- (keyword "implements" *> (qualifiedName `M.sepBy1` comma)) <|> pure []
          let parent = maybe Flow.ParentAbsent (const Flow.ParentDeferred) mExtends
          members <- braces (Flow.withClassScope parent (M.many (gMember grammar isReadonlyAnon)))
          case findPromotedPropertyCollision members of
            Just name -> M.fancyFailure (S.singleton (M.ErrorFail ("Cannot redeclare property $" <> T.unpack name)))
            Nothing -> pure ()
          pure (\sp -> ExprNewAnonClass sp attrs modif args mExtends impls members)
        else do
          guard (null attrs)
          target <- parseNewTarget
          mArgs <- optional (parens (parseArgList (parseArgWith parseExprRec)))
          case mArgs of
            Nothing -> do
              -- An unparenthesized @new@ over a named class is not
              -- dereferenceable in PHP: @new Foo->bar@ is a syntax error,
              -- while @new Foo()->bar@ is valid (Issue #130). Anonymous
              -- classes @new class { ... }@ are terminated by their braces
              -- and may be dereferenced without call parentheses.
              _ <- M.notFollowedBy
                (lookAhead (symbol "->" <|> symbol "?->" <|> doubleColon <|> symbol "["))
              pure (\sp -> ExprNew sp target [])
            Just args -> pure (\sp -> ExprNew sp target args)
      where
        parseNewTarget =
          (ClassTargetExpr <$> parens parseExprRec)
          <|> (toClassTarget <$> parseNewVariable)
          <|> (ClassTargetName <$> parseClassName)

    -- PHP's @new_variable@: a variable, or a static property of a named
    -- class, followed by property, nullsafe property, static property and
    -- array steps. Unlike the postfix chain it admits no calls or class
    -- constants, since it names the class operand of @new@ and @instanceof@.
    parseNewVariable =
      (parseVariableExpr <|> M.try parseNamedStaticProp) >>= chainNewVariable
      where
        parseNamedStaticProp = do
          qn <- parseClassName
          _ <- doubleColon
          vn <- variableName
          let sp = combineSpans (annotation qn) (annotation vn)
          target <- staticAccessTarget (ExprConstFetch (annotation qn) qn)
          pure (ExprStaticPropertyFetch sp target vn)

        chainNewVariable base = do
          mNext <- optional (parseNewVariableStep base)
          case mNext of
            Nothing   -> pure base
            Just next -> chainNewVariable next

        parseNewVariableStep base =
          parseProp
          <|> parseNullsafeProp
          <|> parseStaticProp
          <|> parseArr
          where
            parseProp = do
              _ <- symbol "->"
              (nameSp, name) <- spanned parseMemberName
              let sp = combineSpans (annotation base) nameSp
              pure (ExprPropertyFetch sp base name)

            parseNullsafeProp = do
              _ <- symbol "?->"
              (nameSp, name) <- spanned parseMemberName
              let sp = combineSpans (annotation base) nameSp
              pure (ExprNullsafePropertyFetch sp base name)

            parseStaticProp = do
              _ <- doubleColon
              vn <- variableName
              let sp = combineSpans (annotation base) (annotation vn)
              pure (ExprStaticPropertyFetch sp (toClassTarget base) vn)

            parseArr = do
              _ <- symbol "["
              mIdx <- optional parseExprRec
              (spEnd, _) <- spanned (symbol "]")
              let sp = combineSpans (annotation base) spEnd
              pure (ExprArrayAccess sp base mIdx)

    -- PHP's @class_name_reference@, the right operand of @instanceof@: a
    -- class name, a 'parseNewVariable', or any parenthesized expression.
    -- Calls, class constants and literals need parentheses (Issue #393).
    parseClassNameReference =
      parseParenthesized <|> parseNewVariable <|> withSpan (do
        qn <- parseClassName
        pure (\sp -> ExprConstFetch sp qn))

    parseMatch = withSpan $ do
      _ <- keyword "match"
      subject <- parens parseExprRec
      arms <- braces (M.try (parseMatchArmWith parseExprRec) `M.sepEndBy` comma)
      when (length [() | MatchDefault {} <- arms] > 1) $
        fail "Match expressions may only contain one default arm"
      pure (\sp -> ExprMatch sp subject arms)

    parseArrowFunction = withSpan $ M.try $ do
      attrs1 <- parseAttributesWith parseExprRec
      isStatic <- (True <$ keyword "static") <|> pure False
      attrs2 <- if isStatic then parseAttributesWith parseExprRec else pure []
      let attrs = attrs1 ++ attrs2
      keyword_ "fn"
      byRef <- (True <$ symbol "&") <|> pure False
      params <- parens (parseParamList (gParam grammar))
      retType <- parseReturnType
      _ <- symbol "=>"
      body <- Flow.withFunctionScope parseAssignment
      pure (\sp -> ExprArrowFunction sp attrs byRef isStatic params retType body)

    parseClosure = withSpan $ M.try $ do
      attrs1 <- parseAttributesWith parseExprRec
      isStatic <- (True <$ keyword "static") <|> pure False
      attrs2 <- if isStatic then parseAttributesWith parseExprRec else pure []
      let attrs = attrs1 ++ attrs2
      keyword_ "function"
      byRef <- (True <$ symbol "&") <|> pure False
      params <- parens (parseParamList (gParam grammar))
      uses <- (keyword "use" *> parens (parseClosureUse `M.sepEndBy` comma)) <|> pure []
      retType <- parseReturnType
      body <- braces (Flow.withFunctionScope (gBody grammar))
      pure (\sp -> ExprClosure sp attrs byRef isStatic params uses retType body)
      where
        parseClosureUse = do
          isRef <- (True <$ symbol "&") <|> pure False
          var <- variableName
          pure (var, isRef)

    parseArrayLit = withSpan $ (brackets parseItems <|> (keyword "array" *> parens parseItems))
      where
        parseItems = do
          items <- parseArrayItemWith parseExprRec `M.sepEndBy` comma
          pure (\sp -> ExprArray sp items)

    parseListLit = withSpan $ do
      keyword_ "list"
      items <- parens (parseArrayItemWith parseExprRec `M.sepEndBy` comma)
      pure (\sp -> ExprList sp items)

    parseVariableExpr = withSpan $ do
      v <- parseVar
      pure (\sp -> ExprVar sp v)
      where
        parseVar = parseSimple <|> parseDynamic
        parseSimple = withSpan $ M.try $ do
          vn <- variableName
          pure (\sp -> SimpleVar sp vn)
        parseDynamic = withSpan $ do
          _ <- symbol "$"
          inner <- parseBraced <|> parseVariableExpr
          pure (\sp -> DynamicVar sp inner)
        parseBraced = braces parseExprRec

    parseLiteralExpr = withSpan $ do
      lit <- parseLiteralWith parseExprRec
      pure (\sp -> ExprLit sp lit)

    parseBinaryLeft :: Parser (Expr Span) -> [(Parser a, BinOp)] -> Parser (Expr Span)
    parseBinaryLeft next ops = do
      lhs <- next
      parseRest lhs
      where
        parseRest lhs = do
          mOp <- optional (M.choice [op <$ p | (p, op) <- ops])
          case mOp of
            Nothing -> pure lhs
            Just op -> do
              rhs <- parseOperand next
              let sp = combineSpans (annotation lhs) (annotation rhs)
              parseRest (ExprBinary sp op lhs rhs)

-- | Parse a literal using a custom expression parser for string interpolations.
parseLiteralWith :: Parser (Expr Span) -> Parser (Literal Span)
parseLiteralWith pExpr =
  literalFloat
  <|> literalInt
  <|> literalString pExpr
  <|> literalHeredocOrNowdoc pExpr
  <|> parseBool
  <|> parseNull
  where
    parseBool = withSpan $ do
      val <- (True <$ keyword "true") <|> (False <$ keyword "false")
      pure (\sp -> LitBool sp val)

    parseNull = withSpan $ do
      keyword_ "null"
      pure (\sp -> LitNull sp)

parseArgWith :: Parser (Expr Span) -> Parser (Arg Span)
parseArgWith pExpr = withSpan $ do
  mName <- optional (M.try (spanned (rawIdentifier <* sc) <* colon <* M.notFollowedBy (C.char ':')))
  let mIdent = case mName of
        Nothing -> Nothing
        Just (spId, n) -> Just (Ident spId n)
  isUnpack <- (True <$ symbol "...") <|> pure False
  expr <- pExpr
  pure (\sp -> Arg sp mIdent expr isUnpack)

parseCallArgsWith :: Parser (Expr Span) -> Parser (CallArgs Span)
parseCallArgsWith pExpr = parens $
  (FirstClassCallable <$ M.try (symbol "..." <* lookAhead (symbol ")")))
  <|> (ArgsList <$> parseArgList (parseArgWith pExpr))

parseMatchArmWith :: Parser (Expr Span) -> Parser (MatchArm Span)
parseMatchArmWith pExpr = withSpan $ do
  isDefault <- (True <$ keyword "default") <|> pure False
  if isDefault
    then do
      _ <- symbol "=>"
      body <- pExpr
      pure (\sp -> MatchDefault sp body)
    else do
      conds <- pExpr `M.sepEndBy1` comma
      _ <- symbol "=>"
      body <- pExpr
      pure (\sp -> MatchArm sp conds body)

parseArrayItemWith :: Parser (Expr Span) -> Parser (ArrayItem Span)
parseArrayItemWith pExpr = parseOmittedSlot <|> parseItem
  where
    parseOmittedSlot = do
      _ <- M.lookAhead (C.char ',')
      withSpan (pure (\sp -> ArrayItemEmpty sp))

    parseItem = withSpan $ do
      isSpread <- (True <$ symbol "...") <|> pure False
      if isSpread
        then do
          expr <- pExpr
          pure (\sp -> ArrayItem sp Nothing expr True False)
        else do
          isRef <- (True <$ symbol "&") <|> pure False
          if isRef
            then do
              expr <- refItem
              pure (\sp -> ArrayItem sp Nothing expr False True)
            else do
              kOrV <- pExpr
              isArrow <- (True <$ symbol "=>") <|> pure False
              if isArrow
                then do
                  valRef <- (True <$ symbol "&") <|> pure False
                  v <- if valRef then refItem else pExpr
                  pure (\sp -> ArrayItem sp (Just kOrV) v False valRef)
                else pure (\sp -> ArrayItem sp Nothing kOrV False False)

    -- A by-reference item binds to a single variable, in array literals and
    -- destructuring alike: PHP rejects @[&foo()]@ and @[&$a?->b]@.
    refItem = do
      expr <- pExpr
      when (not (isWritable expr)) $
        fail "Cannot take a reference to a non-writable expression"
      pure expr

-- | Attributes #[ ... ]
parseAttributesWith :: Parser (Expr Span) -> Parser [AttributeGroup Span]
parseAttributesWith pExpr = M.many (parseAttributeGroupWith pExpr)

-- | Parse a single attribute group @#[ ... ]@.
parseAttributeGroupWith :: Parser (Expr Span) -> Parser (AttributeGroup Span)
parseAttributeGroupWith pExpr = withSpan $ do
  _ <- symbol "#["
  attrs <- parseAttributeWith pExpr `M.sepEndBy1` comma
  _ <- symbol "]"
  pure (\sp -> AttributeGroup sp attrs)

-- | Parse an attribute declaration within an attribute group.
parseAttributeWith :: Parser (Expr Span) -> Parser (Attribute Span)
parseAttributeWith pExpr = withSpan $ do
  qn <- qualifiedName
  mArgs <- optional (parens (Flow.deferParentCheck (parseArgList (parseArgWith pExpr))))
  let args = maybe [] id mArgs
  if any argUnpack args
    then fail "Cannot use unpacking in attribute argument list"
    else pure (\sp -> Attribute sp qn args)

data ArgumentPrefix
  = PositionalPrefix
  | NamedPrefix
  | UnpackedPrefix
  | NamedAndUnpackedPrefix

data ArgumentProblem = PositionalAfterUnpack | PositionalAfterNamed
  deriving (Eq, Ord)

data ArgumentHistory = ArgumentHistory !ArgumentPrefix !(S.Set ArgumentProblem)

stepArgument :: ArgumentHistory -> Arg a -> ArgumentHistory
stepArgument (ArgumentHistory prefix problems) arg =
  ArgumentHistory nextPrefix (S.union problems newProblems)
  where
    nextPrefix = case (isJust (argName arg), argUnpack arg) of
      (True, True) -> NamedAndUnpackedPrefix
      (True, False) -> case prefix of
        UnpackedPrefix -> NamedAndUnpackedPrefix
        NamedAndUnpackedPrefix -> NamedAndUnpackedPrefix
        _ -> NamedPrefix
      (False, True) -> case prefix of
        NamedPrefix -> NamedAndUnpackedPrefix
        NamedAndUnpackedPrefix -> NamedAndUnpackedPrefix
        _ -> UnpackedPrefix
      (False, False) -> prefix
    newProblems
      | isNothing (argName arg) && not (argUnpack arg) = case prefix of
          PositionalPrefix -> S.empty
          NamedPrefix -> S.singleton PositionalAfterNamed
          UnpackedPrefix -> S.singleton PositionalAfterUnpack
          NamedAndUnpackedPrefix -> S.fromList [PositionalAfterUnpack, PositionalAfterNamed]
      | otherwise = S.empty

finishArguments :: ArgumentHistory -> Maybe ArgumentProblem
finishArguments (ArgumentHistory _ problems)
  | S.member PositionalAfterUnpack problems = Just PositionalAfterUnpack
  | S.member PositionalAfterNamed problems = Just PositionalAfterNamed
  | otherwise = Nothing

-- | Parse an argument list and reject positional arguments following argument
-- unpacking or following named arguments.
parseArgList :: Parser (Arg Span) -> Parser [Arg Span]
parseArgList p = do
  args <- p `M.sepEndBy` comma
  let history = List.foldl' stepArgument (ArgumentHistory PositionalPrefix S.empty) args
  case finishArguments history of
    Just problem -> M.registerFancyFailure (S.singleton (M.ErrorFail (message problem)))
    Nothing -> pure ()
  pure args
  where
    message PositionalAfterUnpack = "Cannot use positional argument after argument unpacking"
    message PositionalAfterNamed = "Cannot use positional argument after named argument"

data VariadicHistory = NoVariadic | LastWasVariadic | VariadicBeforeEnd

data ParameterHistory = ParameterHistory !(S.Set T.Text) !VariadicHistory !(Maybe T.Text)

data ParameterProblem = DuplicateParameter !T.Text | NonFinalVariadic

stepParameter :: ParameterHistory -> Param a -> ParameterHistory
stepParameter (ParameterHistory names variadic duplicate) param =
  ParameterHistory (S.insert name names) nextVariadic nextDuplicate
  where
    VarName _ name = paramName param
    nextDuplicate = duplicate <|> if S.member name names then Just name else Nothing
    nextVariadic = case variadic of
      NoVariadic | paramVariadic param -> LastWasVariadic
                 | otherwise -> NoVariadic
      LastWasVariadic -> VariadicBeforeEnd
      VariadicBeforeEnd -> VariadicBeforeEnd

finishParameters :: ParameterHistory -> Maybe ParameterProblem
finishParameters (ParameterHistory _ variadic duplicate) = case duplicate of
  Just name -> Just (DuplicateParameter name)
  Nothing -> case variadic of
    VariadicBeforeEnd -> Just NonFinalVariadic
    _ -> Nothing

-- | Parse a parameter list, rejecting duplicate parameter names and
-- variadic parameters before its end.
parseParamList :: Parser (Param Span) -> Parser [Param Span]
parseParamList p = do
  params <- p `M.sepEndBy` comma
  let history = List.foldl' stepParameter (ParameterHistory S.empty NoVariadic Nothing) params
  case finishParameters history of
    Just problem -> M.registerFancyFailure (S.singleton (M.ErrorFail (message problem)))
    Nothing -> pure ()
  pure params
  where
    message (DuplicateParameter name) = "Redefinition of parameter $" <> T.unpack name
    message NonFinalVariadic = "Only the last parameter can be variadic"

-- | Convert an expression to a class target (e.g. constant fetch -> ClassTargetName).
toClassTarget :: Expr a -> ClassTarget a
toClassTarget (ExprConstFetch _ qn) = ClassTargetName qn
toClassTarget e                     = ClassTargetExpr e

-- Parentheses make @parent@ a constant expression whose value supplies the
-- class name. Keep the expression target so the printer preserves them.
staticAccessTarget :: Expr Span -> Parser (ClassTarget Span)
staticAccessTarget base@(ExprConstFetch sp (QualifiedName nameSp NameUnqualified [name]))
  | T.toLower name == "parent" =
      if spanStart sp == spanStart nameSp
        then Flow.checkParentAccess nameSp *> pure (toClassTarget base)
        else pure (ClassTargetExpr base)
staticAccessTarget base = pure (toClassTarget base)

-- | Class name, including late static binding `static`.
parseClassName :: Parser (QualifiedName Span)
parseClassName = qualifiedName <|> staticClassName
  where
    staticClassName = withSpan $ do
      tok <- keyword "static"
      pure (\sp -> QualifiedName sp NameUnqualified [tok])

-- | Whether a parameter declares promoted property modifiers or hooks.
isPromotedParam :: Param a -> Bool
isPromotedParam p =
  isJust (paramVis p)
    || isJust (paramWriteVis p)
    || paramReadonly p
    || paramFinal p
    || not (null (paramHooks p))

-- | First promoted constructor property that collides with an explicit
-- property declaration in the same class or trait body.
findPromotedPropertyCollision :: [ClassMember a] -> Maybe T.Text
findPromotedPropertyCollision members =
  List.find (`S.member` declaredNames) promotedNames
  where
    declaredNames = S.fromList
      [ name
      | MemberProperty pd <- members
      , (VarName _ name, _) <- propItems pd
      ]
    promotedNames =
      [ name
      | MemberMethod md <- members
      , let Ident _ mName = methodName md
      , T.toLower mName == "__construct"
      , p <- methodParams md
      , isPromotedParam p
      , let VarName _ name = paramName p
      ]
