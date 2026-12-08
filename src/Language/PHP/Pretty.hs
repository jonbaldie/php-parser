{-# LANGUAGE OverloadedStrings #-}

module Language.PHP.Pretty
  ( -- * High-level printing functions
    prettyPrint
  , prettyPrintStmt
  , prettyPrintExpr
  , prettyPrintType
    -- * Algebraic Document generators
  , prettyProgram
  , prettyStmt
  , prettyExpr
  , prettyType
  , prettyMember
  , prettyParam
  , HasLeadingTrivia (..)
  ) where

import Data.Char (isAlpha, isAlphaNum, ord)
import Data.Text (Text)
import qualified Data.Text as T
import Numeric (showHex)
import Prettyprinter
import Prettyprinter.Render.Text (renderStrict)

import Language.PHP.AST hiding (annotation)
import qualified Language.PHP.AST as AST (annotation)
import Language.PHP.Span (Span)

-- | An annotation may carry comments that precede the annotated node.
--
-- Only annotation types with an explicit 'HasLeadingTrivia' instance can be
-- printed. The library provides instances for:
--
-- * @Annotated a@, which carries the node's leading comments;
-- * @()@ and 'Span', which carry no comments;
-- * pairs @(a, b)@ where @a@ has an instance, which delegate to the first
--   component, so decorating an annotation with extra metadata (for example
--   via @mapAnnotation (\\a -> (a, info))@) retains its comments.
--
-- There is deliberately no catch-all instance. A custom annotation type
-- without an instance fails to compile at a printing call site instead of
-- silently printing without comments. To migrate such a type, either write
-- an explicit instance delegating to the trivia of the annotation it wraps
-- (or returning @[]@ if it carries none), or project the annotation to a
-- supported type with 'mapAnnotation' before printing.
--
-- Retaining an annotation inside a wrapper (such as the first component of
-- a pair) preserves its comments, whereas deliberately discarding it (for
-- example with @stripAnnotations@, which replaces every annotation by @()@)
-- discards its comments. The class cannot distinguish those two intentions;
-- it only makes the second one visible at the call site.
class HasLeadingTrivia a where
  leadingTrivia :: a -> [Trivia]

instance HasLeadingTrivia (Annotated a) where
  leadingTrivia = annTrivia

instance HasLeadingTrivia () where
  leadingTrivia _ = []

instance HasLeadingTrivia Span where
  leadingTrivia _ = []

instance HasLeadingTrivia a => HasLeadingTrivia (a, b) where
  leadingTrivia = leadingTrivia . fst

prettyLeadingTrivia :: HasLeadingTrivia a => a -> Doc ann -> Doc ann
prettyLeadingTrivia annotation doc = case leadingTrivia annotation of
  [] -> doc
  trivia -> vsep (map prettyTrivia trivia ++ [doc])

prettyTrivia :: Trivia -> Doc ann
prettyTrivia = \case
  CommentLine txt -> "//" <> pretty txt
  CommentBlock txt -> "/*" <> verbatim txt <> "*/"
  DocBlock txt -> "/**" <> verbatim txt <> "*/"

-- | Raw source text, emitted byte for byte.
--
-- 'pretty' turns each embedded newline into 'line', which picks up the
-- enclosing indentation, so text inside a nested block would gain spaces after
-- every newline (Issue #373). Here each newline resets the nesting to zero.
verbatim :: Text -> Doc ann
verbatim txt = nesting $ \i ->
  nest (negate i) (concatWith (\a b -> a <> hardline <> b) (map pretty (T.splitOn "\n" txt)))

-- | The mode the printer is in when an inline HTML region starts.
data HtmlEntry = InHtml | InPhp

-- | An inline HTML region, spelled so that PHP outputs exactly its text.
--
-- PHP drops one newline (LF, CR or CRLF) right after @?>@, and the parser
-- stores the text left after that drop. So text entered from PHP that starts
-- with a newline would lose it on reparse (Issue #375); a separator newline
-- goes first for PHP to drop instead. Text already in HTML mode needs none.
inlineHtml :: HtmlEntry -> Text -> Doc ann
inlineHtml InHtml txt = verbatim txt
inlineHtml InPhp txt = "?>" <> verbatim (separator <> txt) <> "<?php"
  where
    separator
      | T.take 1 txt `elem` ["\n", "\r"] = "\n"
      | otherwise = ""

-- | Render a complete PHP program to formatted Text.
prettyPrint :: HasLeadingTrivia a => Program a -> Text
prettyPrint prog = renderStrict (layoutPretty defaultLayoutOptions (prettyProgram prog))

-- | Render a single statement to formatted Text.
prettyPrintStmt :: HasLeadingTrivia a => Stmt a -> Text
prettyPrintStmt stmt = renderStrict (layoutPretty defaultLayoutOptions (prettyStmt stmt))

-- | Render an expression to formatted Text.
prettyPrintExpr :: HasLeadingTrivia a => Expr a -> Text
prettyPrintExpr expr = renderStrict (layoutPretty defaultLayoutOptions (prettyExpr expr))

-- | Render a type to formatted Text.
prettyPrintType :: HasLeadingTrivia a => Type a -> Text
prettyPrintType typ = renderStrict (layoutPretty defaultLayoutOptions (prettyType typ))

-- | Wadler-Leijen Pretty Document for Program.
prettyProgram :: HasLeadingTrivia a => Program a -> Doc ann
prettyProgram (Program annotation stmts) = case stmts of
  [StmtInlineHtml _ txt] | null trailing -> inlineHtml InHtml txt
  StmtInlineHtml _ txt : rest -> inlineHtml InHtml txt <> php rest
  _ -> php stmts
  where
    -- A program's trivia trails its last statement (see 'Program').
    trailing = leadingTrivia annotation
    php body = "<?php" <> line <> line <> vsep (map prettyStmt body ++ map prettyTrivia trailing)

-- | Pretty Document for Statements.
prettyStmt :: HasLeadingTrivia a => Stmt a -> Doc ann
prettyStmt stmt = prettyLeadingTrivia (AST.annotation stmt) $ case stmt of
  StmtExpr _ expr -> prettyExpr expr <> ";"
  StmtBlock _ stmts ->
    "{" <> line <> indent 4 (vsep (map prettyStmt stmts)) <> line <> "}"
  StmtIf _ cond thens elifs mElse ->
    "if (" <> prettyExpr cond <> ") {" <> line <>
    indent 4 (vsep (map prettyStmt thens)) <> line <>
    "}" <> prettyElifs elifs <> prettyElse mElse
  StmtWhile _ cond stmts ->
    "while (" <> prettyExpr cond <> ") {" <> line <>
    indent 4 (vsep (map prettyStmt stmts)) <> line <> "}"
  StmtDoWhile _ stmts cond ->
    "do {" <> line <> indent 4 (vsep (map prettyStmt stmts)) <> line <>
    "} while (" <> prettyExpr cond <> ");"
  StmtFor _ inits conds incrs stmts ->
    "for (" <> hsep (punctuate "," (map prettyExpr inits)) <> ";" <+>
    hsep (punctuate "," (map prettyExpr conds)) <> ";" <+>
    hsep (punctuate "," (map prettyExpr incrs)) <> ") {" <> line <>
    indent 4 (vsep (map prettyStmt stmts)) <> line <> "}"
  StmtForeach _ arr mKey val byRef stmts ->
    "foreach (" <> prettyExpr arr <+> "as" <+>
    maybe mempty (\k -> prettyExpr k <+> "=>" <+> "") mKey <>
    (if byRef then "&" else "") <> prettyExpr val <> ") {" <> line <>
    indent 4 (vsep (map prettyStmt stmts)) <> line <> "}"
  StmtSwitch _ expr cases ->
    "switch (" <> prettyExpr expr <> ") {" <> line <>
    indent 4 (vsep (map prettyCase cases)) <> line <> "}"
  StmtBreak _ mNum ->
    "break" <> maybe mempty (\n -> " " <> prettyExpr n) mNum <> ";"
  StmtContinue _ mNum ->
    "continue" <> maybe mempty (\n -> " " <> prettyExpr n) mNum <> ";"
  StmtReturn _ mExpr ->
    "return" <> maybe mempty (\e -> " " <> prettyExpr e) mExpr <> ";"
  StmtThrowStmt _ expr -> "throw " <> prettyExpr expr <> ";"
  StmtTry _ tryStmts catches mFinally ->
    "try {" <> line <> indent 4 (vsep (map prettyStmt tryStmts)) <> line <> "}" <>
    hcat (map prettyCatch catches) <>
    maybe mempty (\fin -> " finally {" <> line <> indent 4 (vsep (map prettyStmt fin)) <> line <> "}") mFinally
  StmtNamespace _ mName mStmts ->
    "namespace" <> maybe mempty (\n -> " " <> prettyQualifiedName n) mName <>
    case mStmts of
      Nothing -> ";"
      Just ss -> " {" <> line <> indent 4 (vsep (map prettyStmt ss)) <> line <> "}"
  StmtUse _ ut clauses ->
    "use" <> prettyUseType ut <+> hsep (punctuate "," (map prettyUseClause clauses)) <> ";"
  StmtGroupUse _ ut prefix clauses ->
    "use" <> prettyUseType ut <+> prettyQualifiedName prefix <> "\\{" <>
    hsep (punctuate "," (map prettyUseClause clauses)) <> "};"
  StmtConst _ constDecl -> prettyConstDecl constDecl
  StmtFunction _ funcDecl -> prettyFunctionDecl funcDecl
  StmtClass _ classDecl -> prettyClassDecl classDecl
  StmtInterface _ ifaceDecl -> prettyInterfaceDecl ifaceDecl
  StmtTrait _ traitDecl -> prettyTraitDecl traitDecl
  StmtEnum _ enumDecl -> prettyEnumDecl enumDecl
  StmtEcho _ exprs -> "echo " <> hsep (punctuate "," (map prettyExpr exprs)) <> ";"
  StmtGlobal _ vars -> "global " <> hsep (punctuate "," (map prettyExpr vars)) <> ";"
  StmtStatic _ items ->
    "static " <> hsep (punctuate "," (map prettyStaticItem items)) <> ";"
  StmtDeclare _ dirs mBody ->
    "declare(" <> hsep (punctuate "," (map prettyDeclareDirective dirs)) <> ")" <>
    case mBody of
      Nothing -> ";"
      Just ss -> " {" <> line <> indent 4 (vsep (map prettyStmt ss)) <> line <> "}"
  StmtGoto _ label -> "goto " <> prettyIdent label <> ";"
  StmtLabel _ label -> prettyIdent label <> ":"
  StmtUnset _ targets -> "unset(" <> hsep (punctuate "," (map prettyExpr targets)) <> ");"
  StmtInlineHtml _ txt -> inlineHtml InPhp txt
  StmtHaltCompiler _ txt -> "__halt_compiler();" <> verbatim txt
  StmtEmpty _ -> ";"
  where
    prettyElifs = foldMap (\(c, ss) ->
      " elseif (" <> prettyExpr c <> ") {" <> line <>
      indent 4 (vsep (map prettyStmt ss)) <> line <> "}")
    prettyElse = maybe mempty (\ss ->
      " else {" <> line <> indent 4 (vsep (map prettyStmt ss)) <> line <> "}")
    prettyStaticItem (var, mDef) =
      prettyVarName var <> maybe mempty (\d -> " = " <> prettyExpr d) mDef
    prettyCase switchCase = prettyLeadingTrivia (AST.annotation switchCase) $ case switchCase of
      SwitchCase _ c ss -> "case " <> prettyExpr c <> ":" <> line <> indent 4 (vsep (map prettyStmt ss))
      SwitchDefault _ ss -> "default:" <> line <> indent 4 (vsep (map prettyStmt ss))
    prettyCatch catchClause = prettyLeadingTrivia (AST.annotation catchClause) $ case catchClause of
      CatchClause _ types mVar body ->
        " catch (" <> hcat (punctuate "|" (map prettyQualifiedName types)) <>
        maybe mempty (\v -> " " <> prettyVarName v) mVar <> ") {" <> line <>
        indent 4 (vsep (map prettyStmt body)) <> line <> "}"

prettyDeclareDirective :: HasLeadingTrivia a => DeclareDirective a -> Doc ann
prettyDeclareDirective (DeclareDirective annotation name val) =
  prettyLeadingTrivia annotation $
    prettyIdent name <> "=" <> prettyExpr val

prettyUseType :: UseType -> Doc ann
prettyUseType = \case
  UseNormal -> ""
  UseFunction -> " function"
  UseConst -> " const"

prettyUseClause :: HasLeadingTrivia a => UseClause a -> Doc ann
prettyUseClause (UseClause annotation name mAlias mType) = prettyLeadingTrivia annotation $
  prettyClauseUseType mType <> prettyQualifiedName name <> maybe mempty (\alias -> " as " <> prettyIdent alias) mAlias

prettyClauseUseType :: Maybe UseType -> Doc ann
prettyClauseUseType = \case
  Just UseFunction -> "function "
  Just UseConst -> "const "
  _ -> mempty

-- | Class declarations.
prettyClassDecl :: HasLeadingTrivia a => ClassDecl a -> Doc ann
prettyClassDecl (ClassDecl annotation attrs modif name mExt impls members) = prettyLeadingTrivia annotation $
  prettyAttributes attrs <>
  (if classFinal modif then "final " else "") <>
  (if classAbstract modif then "abstract " else "") <>
  (if classReadonly modif then "readonly " else "") <>
  "class " <> prettyIdent name <>
  maybe mempty (\ext -> " extends " <> prettyQualifiedName ext) mExt <>
  (if null impls then mempty else " implements " <> hsep (punctuate "," (map prettyQualifiedName impls))) <>
  " {" <> line <> indent 4 (vsep (map prettyMember members)) <> line <> "}"

-- | Interface declarations.
prettyInterfaceDecl :: HasLeadingTrivia a => InterfaceDecl a -> Doc ann
prettyInterfaceDecl (InterfaceDecl annotation attrs name extends members) = prettyLeadingTrivia annotation $
  prettyAttributes attrs <>
  "interface " <> prettyIdent name <>
  (if null extends then mempty else " extends " <> hsep (punctuate "," (map prettyQualifiedName extends))) <>
  " {" <> line <> indent 4 (vsep (map prettyMember members)) <> line <> "}"

-- | Trait declarations.
prettyTraitDecl :: HasLeadingTrivia a => TraitDecl a -> Doc ann
prettyTraitDecl (TraitDecl annotation attrs name members) = prettyLeadingTrivia annotation $
  prettyAttributes attrs <>
  "trait " <> prettyIdent name <> " {" <> line <>
  indent 4 (vsep (map prettyMember members)) <> line <> "}"

-- | Enum declarations.
prettyEnumDecl :: HasLeadingTrivia a => EnumDecl a -> Doc ann
prettyEnumDecl (EnumDecl annotation attrs name mBacked impls members) = prettyLeadingTrivia annotation $
  prettyAttributes attrs <>
  "enum " <> prettyIdent name <>
  maybe mempty (\b -> ": " <> prettyType b) mBacked <>
  (if null impls then mempty else " implements " <> hsep (punctuate "," (map prettyQualifiedName impls))) <>
  " {" <> line <> indent 4 (vsep (map prettyMember members)) <> line <> "}"

-- | Class Member pretty printing.
prettyMember :: HasLeadingTrivia a => ClassMember a -> Doc ann
prettyMember = \case
  MemberConst c -> prettyConstDecl c
  MemberProperty p -> prettyPropertyDecl p
  MemberMethod m -> prettyMethodDecl m
  MemberTraitUse tu -> prettyTraitUse tu
  MemberEnumCase ec -> prettyEnumCase ec

prettyConstDecl :: HasLeadingTrivia a => ConstDecl a -> Doc ann
prettyConstDecl (ConstDecl annotation attrs vis isFin mType items) = prettyLeadingTrivia annotation $
  prettyAttributes attrs <>
  maybe mempty (\v -> prettyVisibility v <> " ") vis <>
  (if isFin then "final " else "") <>
  "const " <>
  maybe mempty (\t -> prettyType t <> " ") mType <>
  hsep (punctuate "," (map (\(id', val) -> prettyIdent id' <+> "=" <+> prettyExpr val) items)) <> ";"

prettyPropertyDecl :: HasLeadingTrivia a => PropertyDecl a -> Doc ann
prettyPropertyDecl (PropertyDecl annotation attrs modif mType items hooks) = prettyLeadingTrivia annotation $
  prettyAttributes attrs <>
  maybe mempty (\v -> prettyVisibility v <> " ") (propVis modif) <>
  maybe mempty (\wv -> prettyVisibility wv <> "(set) ") (propWriteVis modif) <>
  (if propStatic modif then "static " else "") <>
  (if propReadonly modif then "readonly " else "") <>
  (if propFinal modif then "final " else "") <>
  (if propAbstract modif then "abstract " else "") <>
  maybe mempty (\t -> prettyType t <> " ") mType <>
  hsep (punctuate "," (map (\(var, mVal) -> prettyVarName var <> maybe mempty (\v -> " = " <> prettyExpr v) mVal) items)) <>
  if null hooks
    then ";"
    else prettyHookList hooks

prettyHookList :: HasLeadingTrivia a => [PropertyHook a] -> Doc ann
prettyHookList hooks = " {" <> line <> indent 4 (vsep (map prettyHook hooks)) <> line <> "}"

prettyHook :: HasLeadingTrivia a => PropertyHook a -> Doc ann
prettyHook (PropertyHook annotation attrs isFinal byRef hookT mParam body) = prettyLeadingTrivia annotation $
  prettyAttributes attrs <>
  (if isFinal then "final " else "") <>
  (if byRef then "&" else "") <>
  (case hookT of HookGet -> "get"; HookSet -> "set") <>
  maybe mempty (\(var, mTyp) -> "(" <> maybe mempty (\t -> prettyType t <> " ") mTyp <> prettyVarName var <> ")") mParam <>
  case body of
    HookExpr e -> " => " <> prettyExpr e <> ";"
    HookBlock ss -> " {" <> line <> indent 4 (vsep (map prettyStmt ss)) <> line <> "}"
    HookAbstract -> ";"

prettyMethodDecl :: HasLeadingTrivia a => MethodDecl a -> Doc ann
prettyMethodDecl (MethodDecl annotation attrs modif byRef name params retType body) = prettyLeadingTrivia annotation $
  prettyAttributes attrs <>
  maybe mempty (\v -> prettyVisibility v <> " ") (methodVis modif) <>
  (if methodStatic modif then "static " else "") <>
  (if methodFinal modif then "final " else "") <>
  (if methodAbstract modif then "abstract " else "") <>
  "function " <> (if byRef then "&" else "") <> prettyIdent name <>
  "(" <> hsep (punctuate "," (map prettyParam params)) <> ")" <>
  maybe mempty (\r -> ": " <> prettyType r) retType <>
  case body of
    Nothing -> ";"
    Just ss -> " {" <> line <> indent 4 (vsep (map prettyStmt ss)) <> line <> "}"

prettyParam :: HasLeadingTrivia a => Param a -> Doc ann
prettyParam (Param annotation attrs vis wVis isRo isFinal mType byRef isVariadic name mDef hooks) = prettyLeadingTrivia annotation $
  prettyAttributes attrs <>
  maybe mempty (\v -> prettyVisibility v <> " ") vis <>
  maybe mempty (\wv -> prettyVisibility wv <> "(set) ") wVis <>
  (if isRo then "readonly " else "") <>
  (if isFinal then "final " else "") <>
  maybe mempty (\t -> prettyType t <> " ") mType <>
  (if byRef then "&" else "") <>
  (if isVariadic then "..." else "") <>
  prettyVarName name <>
  maybe mempty (\d -> " = " <> prettyExpr d) mDef <>
  (if null hooks then mempty else prettyHookList hooks)

prettyFunctionDecl :: HasLeadingTrivia a => FunctionDecl a -> Doc ann
prettyFunctionDecl (FunctionDecl annotation attrs byRef name params retType body) = prettyLeadingTrivia annotation $
  prettyAttributes attrs <>
  "function " <> (if byRef then "&" else "") <> prettyIdent name <>
  "(" <> hsep (punctuate "," (map prettyParam params)) <> ")" <>
  maybe mempty (\r -> ": " <> prettyType r) retType <>
  " {" <> line <> indent 4 (vsep (map prettyStmt body)) <> line <> "}"

prettyTraitUse :: HasLeadingTrivia a => TraitUse a -> Doc ann
prettyTraitUse (TraitUse annotation names adapts) = prettyLeadingTrivia annotation $
  "use " <> hsep (punctuate "," (map prettyQualifiedName names)) <>
  if null adapts
    then ";"
    else " {" <> line <> indent 4 (vsep (map prettyAdaptation adapts)) <> line <> "}"
  where
    prettyAdaptation adaptation = prettyLeadingTrivia (AST.annotation adaptation) $ case adaptation of
      TraitPrecedence _ tr met others ->
        prettyQualifiedName tr <> "::" <> prettyIdent met <+> "insteadof " <>
        hsep (punctuate "," (map prettyQualifiedName others)) <> ";"
      TraitAlias _ mTr met vis mNew ->
        maybe mempty (\tr -> prettyQualifiedName tr <> "::") mTr <>
        prettyIdent met <+> "as" <>
        maybe mempty (\v -> " " <> prettyVisibility v) vis <>
        maybe mempty (\n -> " " <> prettyIdent n) mNew <> ";"

prettyEnumCase :: HasLeadingTrivia a => EnumCase a -> Doc ann
prettyEnumCase (EnumCase annotation attrs name mVal) = prettyLeadingTrivia annotation $
  prettyAttributes attrs <> "case " <> prettyIdent name <>
  maybe mempty (\v -> " = " <> prettyExpr v) mVal <> ";"

prettyVisibility :: Visibility -> Doc ann
prettyVisibility = \case
  Public -> "public"
  Protected -> "protected"
  Private -> "private"

prettyAttributes :: HasLeadingTrivia a => [AttributeGroup a] -> Doc ann
prettyAttributes = foldMap (\attrs -> prettyAttributeGroup attrs <> line)

prettyAttributesInline :: HasLeadingTrivia a => [AttributeGroup a] -> Doc ann
prettyAttributesInline = hsep . map prettyAttributeGroup

prettyAttributeGroup :: HasLeadingTrivia a => AttributeGroup a -> Doc ann
prettyAttributeGroup (AttributeGroup annotation attrs) = prettyLeadingTrivia annotation $
  "#[" <> hsep (punctuate "," (map prettyAttr attrs)) <> "]"
  where
    prettyAttr (Attribute attrAnnotation name args) = prettyLeadingTrivia attrAnnotation $
      prettyQualifiedName name <>
      if null args
        then mempty
        else "(" <> hsep (punctuate "," (map prettyArg args)) <> ")"

prettyArg :: HasLeadingTrivia a => Arg a -> Doc ann
prettyArg (Arg annotation mName expr isUnpack) = prettyLeadingTrivia annotation $
  maybe mempty (\name -> prettyIdent name <> ": ") mName <>
  (if isUnpack then "..." else "") <>
  prettyExpr expr

-- | Pretty document for PHP Expressions.
prettyExpr :: HasLeadingTrivia a => Expr a -> Doc ann
prettyExpr expr = prettyLeadingTrivia (AST.annotation expr) $ case expr of
  ExprVar _ v -> prettyVar v
  ExprLit _ l -> prettyLiteral l
  ExprBinary _ OpPow lhs rhs ->
    parens (prettyPowLhs lhs <+> prettyBinOp OpPow <+> prettySubExpr rhs)
  ExprBinary _ OpInstanceof lhs rhs ->
    parens (prettySubExpr lhs <+> prettyBinOp OpInstanceof <+> prettyClassNameReference rhs)
  ExprBinary _ op lhs rhs ->
    parens (prettySubExpr lhs <+> prettyBinOp op <+> prettySubExpr rhs)
  ExprUnary _ op e -> prettyUnary op e
  ExprAssign _ mOp lhs rhs ->
    prettySubExpr lhs <+> prettyAssignOp mOp <+> prettySubExpr rhs
  ExprAssignRef _ lhs rhs ->
    prettySubExpr lhs <+> "=&" <+> prettySubExpr rhs
  ExprTernary _ cond (Just t) f ->
    parens (prettySubExpr cond <+> "?" <+> prettySubExpr t <+> ":" <+> prettySubExpr f)
  ExprTernary _ cond Nothing f ->
    parens (prettySubExpr cond <+> "?:" <+> prettySubExpr f)
  ExprNullCoalesce _ lhs rhs ->
    parens (prettySubExpr lhs <+> "??" <+> prettySubExpr rhs)
  ExprClone _ obj Nothing -> "clone " <> prettySubExpr obj
  ExprClone _ obj (Just with) ->
    "clone(" <> prettySubExpr obj <> ", " <> prettySubExpr with <> ")"
  ExprNew _ target args ->
    "new " <> prettyNewTarget target <> "(" <> hsep (punctuate "," (map prettyArg args)) <> ")"
  ExprNewAnonClass _ attrs modif args ext impls members ->
    "new " <> prettyAttributesInline attrs <>
    (if classReadonly modif then "readonly " else "") <> "class(" <>
    hsep (punctuate "," (map prettyArg args)) <> ")" <>
    maybe mempty (\e -> " extends " <> prettyQualifiedName e) ext <>
    (if null impls then mempty else " implements " <> hsep (punctuate "," (map prettyQualifiedName impls))) <>
    " {" <> line <> indent 4 (vsep (map prettyMember members)) <> line <> "}"
  ExprCall _ fn args -> prettyCallBase fn args <> prettyCallArgs args
  ExprMethodCall _ obj member args ->
    prettyPostfixBase obj <> "->" <> prettyMemberName member <> prettyCallArgs args
  ExprNullsafeMethodCall _ obj member args ->
    prettyPostfixBase obj <> "?->" <> prettyMemberName member <> prettyCallArgs args
  ExprPropertyFetch _ obj member ->
    prettyPostfixBase obj <> "->" <> prettyMemberName member
  ExprNullsafePropertyFetch _ obj member ->
    prettyPostfixBase obj <> "?->" <> prettyMemberName member
  ExprStaticCall _ target member args ->
    prettyTarget target <> "::" <> prettyMemberName member <> prettyCallArgs args
  ExprStaticPropertyFetch _ target var ->
    prettyTarget target <> "::" <> prettyVarName var
  ExprDynamicStaticPropertyFetch _ target nameExpr ->
    prettyTarget target <> "::" <> prettyDynamicVarName nameExpr
  ExprClassConstFetch _ target constName ->
    prettyTarget target <> "::" <> prettyConstName constName
  ExprArray _ items ->
    "[" <> prettyArrayItems items <> "]"
  ExprList _ items ->
    "list(" <> prettyArrayItems items <> ")"
  ExprArrayAccess _ arr mIdx ->
    prettyPostfixBase arr <> "[" <> maybe mempty prettyExpr mIdx <> "]"
  ExprMatch _ subject arms ->
    "match (" <> prettyExpr subject <> ") {" <> line <>
    indent 4 (vsep (punctuate "," (map prettyMatchArm arms))) <> line <> "}"
  ExprClosure _ attrs byRef isStat params uses retType stmts ->
    prettyAttributes attrs <>
    (if isStat then "static " else "") <> "function " <> (if byRef then "&" else "") <>
    "(" <> hsep (punctuate "," (map prettyParam params)) <> ")" <>
    (if null uses then mempty else " use (" <> hsep (punctuate "," (map (\(v, r) -> (if r then "&" else "") <> prettyVarName v) uses)) <> ")") <>
    maybe mempty (\r -> ": " <> prettyType r) retType <>
    " {" <> line <> indent 4 (vsep (map prettyStmt stmts)) <> line <> "}"
  ExprArrowFunction _ attrs byRef isStat params retType bodyExpr ->
    prettyAttributes attrs <>
    (if isStat then "static " else "") <> "fn " <> (if byRef then "&" else "") <>
    "(" <> hsep (punctuate "," (map prettyParam params)) <> ")" <>
    maybe mempty (\r -> ": " <> prettyType r) retType <+> "=> " <> prettyExpr bodyExpr
  ExprYield _ mK mV ->
    "yield" <> maybe mempty (\k -> " " <> prettySubExpr k <+> "=>") mK <>
    maybe mempty (\v -> " " <> prettyExpr v) mV
  ExprYieldFrom _ e -> "yield from " <> prettyExpr e
  ExprCast _ ct e -> "(" <> prettyCastType ct <> ")" <> prettySubExpr e
  ExprIsset _ es -> "isset(" <> hsep (punctuate "," (map prettyExpr es)) <> ")"
  ExprEmpty _ e -> "empty(" <> prettyExpr e <> ")"
  ExprEval _ e -> "eval(" <> prettyExpr e <> ")"
  ExprInclude _ inc e -> prettyInclude inc <+> prettyExpr e
  ExprPrint _ e -> "print " <> prettyExpr e
  ExprShellExec _ parts -> "`" <> foldMap (prettyStringPart (verbatim . escapeBacktickText)) parts <> "`"
  ExprExit _ kind mStatus -> prettyExitKind kind <> maybe mempty (\e -> "(" <> prettyExpr e <> ")") mStatus
  ExprThrow _ e -> "throw " <> prettyExpr e
  ExprConstFetch _ qn -> prettyQualifiedName qn

-- | Render an expression in an operator-operand position. Assignment,
-- yield, yield from, arrow functions, throw, include, and print bind more loosely
-- than every operator that can enclose them, so an operand-position construct
-- must be parenthesized to survive re-parsing.
prettySubExpr :: HasLeadingTrivia a => Expr a -> Doc ann
prettySubExpr e
  | needsAssignParens e = parens (prettyExpr e)
  | otherwise           = prettyExpr e

-- | Render the right operand of @instanceof@. PHP admits only a class name or
-- a call-free variable chain there, so anything else, such as a call, class
-- constant or literal, must be parenthesized (Issue #393).
prettyClassNameReference :: HasLeadingTrivia a => Expr a -> Doc ann
prettyClassNameReference e = case e of
  ExprConstFetch {} -> prettyExpr e
  _ | isNewVariable e -> prettyExpr e
    | otherwise       -> parens (prettyExpr e)
  where
    isNewVariable = \case
      ExprVar {}                         -> True
      ExprPropertyFetch _ base _         -> isNewVariable base
      ExprNullsafePropertyFetch _ base _ -> isNewVariable base
      ExprArrayAccess _ base _           -> isNewVariable base
      -- 'prettyTarget' parenthesizes any class expression but a variable,
      -- and @($a->b)::$c@ is not a class name reference.
      ExprStaticPropertyFetch _ target _ -> case target of
        ClassTargetName {}         -> True
        ClassTargetExpr ExprVar {} -> True
        ClassTargetExpr _          -> False
      ExprDynamicStaticPropertyFetch _ target _ -> case target of
        ClassTargetName {}         -> True
        ClassTargetExpr ExprVar {} -> True
        ClassTargetExpr _          -> False
      _                                  -> False

needsAssignParens :: Expr a -> Bool
needsAssignParens = \case
  ExprAssign {}        -> True
  ExprAssignRef {}     -> True
  ExprYield {}         -> True
  ExprYieldFrom {}     -> True
  ExprClosure {}       -> True
  ExprArrowFunction {} -> True
  ExprThrow {}         -> True
  ExprInclude {}       -> True
  ExprPrint {}         -> True
  _                    -> False

prettyBinOp :: BinOp -> Doc ann
prettyBinOp = \case
  OpAdd -> "+"
  OpSub -> "-"
  OpMul -> "*"
  OpDiv -> "/"
  OpMod -> "%"
  OpPow -> "**"
  OpConcat -> "."
  OpBitAnd -> "&"
  OpBitOr -> "|"
  OpBitXor -> "^"
  OpShiftLeft -> "<<"
  OpShiftRight -> ">>"
  OpEq -> "=="
  OpIdentical -> "==="
  OpNotEq -> "!="
  OpNotIdentical -> "!=="
  OpLt -> "<"
  OpLte -> "<="
  OpGt -> ">"
  OpGte -> ">="
  OpSpaceship -> "<=>"
  OpBoolAnd -> "&&"
  OpBoolOr -> "||"
  OpLogicalAnd -> "and"
  OpLogicalOr -> "or"
  OpLogicalXor -> "xor"
  OpInstanceof -> "instanceof"
  OpPipe -> "|>"
  OpCoalesce -> "??"

prettyUnary :: HasLeadingTrivia a => UnOp -> Expr a -> Doc ann
prettyUnary op e = case op of
  -- Postfix ++/-- bind tighter than the prefix operators above them, so
  -- the operand takes the same parenthesization as every other postfix
  -- base (e.g. ((int)$x)++, else (int)$x++ reparses as (int)($x++)).
  OpPreInc -> "++" <> prettySubExpr e
  OpPostInc -> prettyPostfixBase e <> "++"
  OpPreDec -> "--" <> prettySubExpr e
  OpPostDec -> prettyPostfixBase e <> "--"
  OpUnaryPlus ->
    let spaceSep = case e of
          ExprUnary _ OpUnaryPlus _ -> " "
          ExprUnary _ OpPreInc _    -> " "
          _                         -> mempty
    in "+" <> spaceSep <> prettySubExpr e
  OpUnaryMinus ->
    let spaceSep = case e of
          ExprUnary _ OpUnaryMinus _ -> " "
          ExprUnary _ OpPreDec _     -> " "
          _                          -> mempty
    in "-" <> spaceSep <> prettySubExpr e
  OpBoolNot -> "!" <> prettySubExpr e
  OpBitNot -> "~" <> prettySubExpr e
  OpErrorSuppress -> "@" <> prettySubExpr e

-- | Render the left operand of "**". Exponentiation binds tighter than the
-- prefix operators and casts, so an unparenthesized "-2 ** 2" reparses as
-- "-(2 ** 2)"; such an operand must keep its own parentheses.
prettyPowLhs :: HasLeadingTrivia a => Expr a -> Doc ann
prettyPowLhs e
  | bindsLooserThanPow e = parens (prettyExpr e)
  | otherwise            = prettySubExpr e
  where
    bindsLooserThanPow = \case
      ExprCast {}                    -> True
      ExprUnary _ OpUnaryPlus _      -> True
      ExprUnary _ OpUnaryMinus _     -> True
      ExprUnary _ OpBitNot _         -> True
      ExprUnary _ OpBoolNot _        -> True
      ExprUnary _ OpErrorSuppress _  -> True
      _                              -> False

prettyAssignOp :: Maybe BinOp -> Doc ann
prettyAssignOp = \case
  Nothing -> "="
  Just op -> prettyBinOp op <> "="

prettyCallArgs :: HasLeadingTrivia a => CallArgs a -> Doc ann
prettyCallArgs = \case
  ArgsList args -> "(" <> hsep (punctuate "," (map prettyArg args)) <> ")"
  FirstClassCallable -> "(...)"

prettyCallBase :: HasLeadingTrivia a => Expr a -> CallArgs a -> Doc ann
prettyCallBase e@(ExprExit _ _ Nothing) FirstClassCallable = prettyExpr e
prettyCallBase e args
  | needsCallParens e args = parens (prettyExpr e)
  | otherwise              = prettyPostfixBase e

needsCallParens :: Expr a -> CallArgs a -> Bool
needsCallParens (ExprExit _ _ Nothing) FirstClassCallable = False
needsCallParens (ExprExit {}) _                           = True
needsCallParens (ExprPropertyFetch {}) _                  = True
needsCallParens (ExprNullsafePropertyFetch {}) _          = True
needsCallParens (ExprStaticPropertyFetch {}) _            = True
needsCallParens (ExprDynamicStaticPropertyFetch {}) _     = True
needsCallParens (ExprClassConstFetch {}) _                = True
needsCallParens (ExprYield {}) _                          = True
needsCallParens (ExprYieldFrom {}) _                      = True
needsCallParens (ExprArrowFunction {}) _                  = True
needsCallParens (ExprThrow {}) _                          = True
needsCallParens _ _                                       = False

prettyPostfixBase :: HasLeadingTrivia a => Expr a -> Doc ann
prettyPostfixBase e
  | needsPostfixParens e = parens (prettyExpr e)
  | otherwise            = prettyExpr e

needsPostfixParens :: Expr a -> Bool
needsPostfixParens = \case
  -- Bare new-expression dereferencing is only supported since PHP 8.4.
  ExprNew {}           -> True
  ExprNewAnonClass {}  -> True
  ExprCast {}          -> True
  ExprUnary {}         -> True
  ExprClone {}         -> True
  ExprAssign {}        -> True
  ExprAssignRef {}     -> True
  ExprYield {}         -> True
  ExprYieldFrom {}     -> True
  ExprClosure {}       -> True
  ExprMatch {}         -> True
  ExprArrowFunction {} -> True
  ExprThrow {}         -> True
  ExprInclude {}       -> True
  ExprPrint {}         -> True
  ExprShellExec {}     -> True
  ExprIsset {}         -> True
  ExprEmpty {}         -> True
  ExprEval {}          -> True
  ExprExit {}          -> True
  ExprCall _ (ExprExit _ _ Nothing) FirstClassCallable -> True
  ExprLit _ (LitInt {})                 -> True
  ExprLit _ (LitFloat {})               -> True
  ExprLit _ (LitHeredoc {})             -> True
  ExprLit _ (LitHeredocInterpolated {}) -> True
  _                    -> False

prettyNewTarget :: HasLeadingTrivia a => ClassTarget a -> Doc ann
prettyNewTarget = \case
  ClassTargetName qn -> prettyQualifiedName qn
  ClassTargetExpr e
    | isDynamicTarget e -> prettyExpr e
    | otherwise         -> parens (prettyExpr e)
  where
    isDynamicTarget = \case
      ExprVar {}                   -> True
      ExprPropertyFetch {}         -> True
      ExprNullsafePropertyFetch {}  -> True
      ExprArrayAccess {}           -> True
      ExprStaticPropertyFetch {}   -> True
      ExprDynamicStaticPropertyFetch {} -> True
      _                            -> False

prettyTarget :: HasLeadingTrivia a => ClassTarget a -> Doc ann
prettyTarget = \case
  ClassTargetName qn -> prettyQualifiedName qn
  ClassTargetExpr e -> case e of
    ExprVar {} -> prettyExpr e
    ExprClassConstFetch {} -> prettyExpr e
    _          -> parens (prettyExpr e)

prettyMemberName :: HasLeadingTrivia a => MemberName a -> Doc ann
prettyMemberName = \case
  MemberIdent id' -> prettyIdent id'
  MemberExpr e -> case e of
    ExprVar {} -> prettyExpr e
    _          -> "{" <> prettyExpr e <> "}"

prettyConstName :: HasLeadingTrivia a => ClassConstName a -> Doc ann
prettyConstName = \case
  ConstNameIdent id' -> prettyIdent id'
  ConstNameDynamic e -> "{" <> prettyExpr e <> "}"

-- An omitted slot needs a following comma even when it is the final item.
prettyArrayItems :: HasLeadingTrivia a => [ArrayItem a] -> Doc ann
prettyArrayItems = hsep . go
  where
    go [] = []
    go [item@ArrayItemEmpty {}] = [prettyArrayItem item <> ","]
    go [item] = [prettyArrayItem item]
    go (item : rest) = (prettyArrayItem item <> ",") : go rest

prettyArrayItem :: HasLeadingTrivia a => ArrayItem a -> Doc ann
prettyArrayItem = \case
  ArrayItem annotation mKey val isUnpack isByRef -> prettyLeadingTrivia annotation $
    maybe mempty (\k -> prettyExpr k <+> "=> ") mKey <>
    (if isUnpack then "..." else "") <>
    (if isByRef then "&" else "") <>
    prettyExpr val
  ArrayItemEmpty annotation -> prettyLeadingTrivia annotation mempty

prettyMatchArm :: HasLeadingTrivia a => MatchArm a -> Doc ann
prettyMatchArm arm = prettyLeadingTrivia (AST.annotation arm) $ case arm of
  MatchArm _ conds res ->
    hsep (punctuate "," (map prettyExpr conds)) <+> "=> " <> prettyExpr res
  MatchDefault _ res -> "default => " <> prettyExpr res

prettyLiteral :: HasLeadingTrivia a => Literal a -> Doc ann
prettyLiteral literal = prettyLeadingTrivia (AST.annotation literal) $ case literal of
  LitInt _ _ raw -> pretty raw
  LitFloat _ _ raw -> pretty raw
  LitString _ _ raw -> verbatim (if isQuotedString raw then raw else quoteString raw)
  LitInterpolated _ parts -> "\"" <> foldMap (prettyStringPart (verbatim . escapeInterpText)) parts <> "\""
  LitHeredoc _ tag _ False raw -> "<<<" <> pretty tag <> line <> pretty raw <> line <> pretty tag
  LitHeredoc _ tag _ True raw -> "<<<'" <> pretty tag <> "'" <> line <> pretty raw <> line <> pretty tag
  LitHeredocInterpolated _ tag parts ->
    "<<<" <> pretty tag <> line <> prettyHeredocParts tag parts <> line <> pretty tag
  LitBool _ True -> "true"
  LitBool _ False -> "false"
  LitNull _ -> "null"
  where
    -- Only the first part of a heredoc body starts a line: every later text
    -- part follows an expression. The body is indented along with its closing
    -- label, which PHP strips again, so heredoc text keeps using 'pretty'.
    prettyHeredocParts tag = mconcat . zipWith (prettyHeredocPart tag) (AtLineStart : repeat InsideLine)
    prettyHeredocPart tag position = prettyStringPart (pretty . escapeHeredocText tag position)
    quoteString t = "'" <> T.concatMap escapeSingleChar t <> "'"
    escapeSingleChar '\\' = "\\\\"
    escapeSingleChar '\'' = "\\'"
    escapeSingleChar c = T.singleton c

-- | One part of an interpolating string, its literal text rendered by
-- @literal@.
prettyStringPart :: HasLeadingTrivia a => (Text -> Doc ann) -> StringPart a -> Doc ann
prettyStringPart literal = \case
  StrLit t -> literal t
  StrExpr e -> case isSimpleUnquotedArrayAccess e of
    Just (var, raw) -> prettyVar var <> "[" <> pretty raw <> "]"
    Nothing -> "{" <> prettyExpr e <> "}"
  where
    isSimpleUnquotedArrayAccess = \case
      ExprArrayAccess _ (ExprVar _ v@(SimpleVar _ _)) (Just (ExprLit _ (LitString _ _ raw)))
        | not (isQuotedString raw) -> Just (v, raw)
      _ -> Nothing

isQuotedString :: Text -> Bool
isQuotedString t =
  let t' = if T.isPrefixOf "b" t || T.isPrefixOf "B" t then T.drop 1 t else t
  in (T.isPrefixOf "'" t' && T.isSuffixOf "'" t' && T.length t' >= 2) ||
     (T.isPrefixOf "\"" t' && T.isSuffixOf "\"" t' && T.length t' >= 2)

-- | Re-emit the escapes the lexer decoded away in interpolated-string text
-- parts: a backslash is doubled so it survives re-decoding, double quotes are
-- escaped so they don't terminate the string (Issue #111), and a dollar that
-- would otherwise reparse as @$name@ or @${name}@ interpolation is escaped
-- (Issue #88, Issue #144).
escapeInterpText :: Text -> Text
escapeInterpText = escapeInterpolatingText (Just '"')

-- | Re-emit the escapes the lexer decoded away in backtick-command text parts:
-- those of 'escapeInterpText', with the backtick taking the double quote's
-- place (Issue #304).
escapeBacktickText :: Text -> Text
escapeBacktickText = escapeInterpolatingText (Just '`')

data TextPosition = AtLineStart | InsideLine

-- | Re-emit the escapes the lexer decoded away in heredoc text parts. They are
-- those of 'escapeInterpText', except that a double quote needs none. A line
-- that would read as the closing label has the label's first character written
-- as a hex escape, so the printed heredoc does not end early (Issue #234).
escapeHeredocText :: Text -> TextPosition -> Text -> Text
escapeHeredocText tag position =
  T.intercalate "\n" . zipWith escapeLine (position : repeat AtLineStart) . T.splitOn "\n"
  where
    escapeLine linePosition l
      | AtLineStart <- linePosition
      , (lead, rest) <- T.span (\c -> c == ' ' || c == '\t') l
      , Just (c, afterFirst) <- T.uncons rest
      , closesHeredoc rest
      , c < '\x80'
      = lead <> "\\x" <> T.justifyRight 2 '0' (T.pack (showHex (ord c) "")) <> escapeInterpolatingText Nothing afterFirst
      | otherwise = escapeInterpolatingText Nothing l
    closesHeredoc rest = case T.stripPrefix tag rest of
      Just after -> maybe True (not . isIdentChar . fst) (T.uncons after)
      Nothing -> False
    isIdentChar c = isAlphaNum c || c == '_' || c >= '\x80'

-- | Escape the text of an interpolating string whose own quote, if any, is
-- @quote@.
escapeInterpolatingText :: Maybe Char -> Text -> Text
escapeInterpolatingText quote = T.concat . go False
  where
    go afterBrace input = case T.uncons input of
      Nothing -> []
      Just ('\\', rest) -> "\\\\" : go False rest
      Just (c, rest) | Just c == quote -> T.pack ['\\', c] : go False rest
      Just ('$', rest) -> (if afterBrace || T.null rest || startsInterpolation rest then "\\$" else "$") : go False rest
      Just (c, rest) -> T.singleton c : go (c == '{') rest
    startsInterpolation rest = case T.uncons rest of
      Just (c, _) -> isAlpha c || c == '_' || c >= '\x80' || c == '{'
      Nothing -> False

prettyVar :: HasLeadingTrivia a => Var a -> Doc ann
prettyVar variable = prettyLeadingTrivia (AST.annotation variable) $ case variable of
  SimpleVar _ vn -> prettyVarName vn
  DynamicVar _ e -> prettyDynamicVarName e

prettyDynamicVarName :: HasLeadingTrivia a => Expr a -> Doc ann
prettyDynamicVarName = \case
  ExprVar _ innerVar -> "$" <> prettyVar innerVar
  e                  -> "${" <> prettyExpr e <> "}"

prettyCastType :: CastType -> Doc ann
prettyCastType = \case
  CastInt -> "int"
  CastFloat -> "float"
  CastString -> "string"
  CastBool -> "bool"
  CastArray -> "array"
  CastObject -> "object"

prettyExitKind :: ExitKind -> Doc ann
prettyExitKind = \case
  ExitExit -> "exit"
  ExitDie -> "die"

prettyInclude :: IncludeType -> Doc ann
prettyInclude = \case
  IncInclude -> "include"
  IncIncludeOnce -> "include_once"
  IncRequire -> "require"
  IncRequireOnce -> "require_once"

prettyIdent :: HasLeadingTrivia a => Ident a -> Doc ann
prettyIdent (Ident annotation name) = prettyLeadingTrivia annotation (pretty name)

prettyVarName :: HasLeadingTrivia a => VarName a -> Doc ann
prettyVarName (VarName annotation name) = prettyLeadingTrivia annotation ("$" <> pretty name)

prettyQualifiedName :: HasLeadingTrivia a => QualifiedName a -> Doc ann
prettyQualifiedName (QualifiedName annotation kind parts) = prettyLeadingTrivia annotation $
  case kind of
    NameFullyQualified -> "\\" <> pretty (T.intercalate "\\" parts)
    NameRelative -> "namespace\\" <> pretty (T.intercalate "\\" parts)
    _ -> pretty (T.intercalate "\\" parts)

-- | Pretty document for PHP Types (supports DNF, unions, intersections).
prettyType :: HasLeadingTrivia a => Type a -> Doc ann
prettyType typ = prettyLeadingTrivia (AST.annotation typ) $ case typ of
  SimpleType _ qn -> prettyQualifiedName qn
  NullableType _ t -> "?" <> prettyType t
  UnionType _ ts -> hcat (punctuate "|" (map prettyType ts))
  IntersectionType _ ts -> hcat (punctuate "&" (map prettyType ts))
  DNFType _ ts -> parens (hcat (punctuate "&" (map prettyType ts)))
