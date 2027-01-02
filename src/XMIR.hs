{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE NumericUnderscores #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE TemplateHaskell #-}

-- SPDX-FileCopyrightText: Copyright (c) 2025 Objectionary.com
-- SPDX-License-Identifier: MIT

module XMIR
  ( expressionToXMIR
  , printXMIR
  , toName
  , parseXMIR
  , parseXMIRThrows
  , xmirToPhi
  , xmirAtoms
  , renameAtoms
  , Atoms
  , defaultXmirContext
  , escapeXML
  , escapeXMLText
  , gitRevision
  , xmirTime
  , XmirContext (XmirContext)
  )
where

import AST
import Bytes (btsIsUtf8, btsSize, btsToNum, btsToStr)
import Control.Exception (Exception (displayException), throwIO)
import Control.Monad (unless, when)
import Data.Bifunctor (bimap)
import Data.Char (isAsciiLower, isAsciiUpper, isDigit)
import Data.Foldable (foldlM)
import Data.List (find, groupBy, intercalate, partition)
import qualified Data.Map as M
import Data.Maybe (catMaybes, fromMaybe)
import qualified Data.Text as T
import qualified Data.Text.Lazy as TL
import qualified Data.Text.Lazy.Builder as TB
import Data.Time (UTCTime (utctDayTime), diffTimeToPicoseconds, diffUTCTime, getCurrentTime)
import Data.Time.Format (defaultTimeLocale, formatTime)
import Data.Version (showVersion)
import Development.GitRev (gitHash)
import Misc
import Parser (parseAttribute, parseBytes)
import Paths_phino (version)
import Printer
import Text.Printf (printf)
import Text.XML
import qualified Text.XML.Cursor as C

data XmirContext = XmirContext
  { _omitListing :: Bool
  , _omitComments :: Bool
  , _hideRho :: Bool
  , _listing :: Expression -> String
  , _atoms :: Atoms
  }

type Atoms = M.Map T.Text String

gitRevision :: String
gitRevision = take 7 $(gitHash)

defaultXmirContext :: XmirContext
defaultXmirContext = XmirContext True True False (const "") M.empty

data XMIRException
  = UnsupportedTopExpression Expression
  | UnsupportedExpression Expression
  | UnsupportedBinding Binding
  | CouldNotParseXMIR String
  | InvalidXMIRFormat String C.Cursor
  deriving (Exception)

instance Show XMIRException where
  show (UnsupportedTopExpression expr) = printf "XMIR does not support such top-level expression:\n%s" (printExpression expr)
  show (UnsupportedExpression expr) = printf "XMIR does not support such expression:\n%s" (printExpression expr)
  show (UnsupportedBinding bd) = printf "XMIR does not support such bindings: %s" (printBinding bd)
  show (CouldNotParseXMIR msg) = printf "Couldn't parse given XMIR, cause: %s" msg
  show (InvalidXMIRFormat msg cur) =
    printf
      "Couldn't traverse though given XMIR, cause: %s\nXMIR:\n%s"
      msg
      ( case C.node cur of
          NodeElement el -> printXMIR (Document (Prologue [] Nothing []) el [])
          _ -> "Unknown"
      )

toName :: String -> Name
toName str = Name (T.pack str) Nothing Nothing

element :: String -> [(String, String)] -> [Node] -> Element
element name attrs children =
  let name' = toName name
      attrs' = M.fromList (map (bimap toName T.pack) attrs)
   in Element name' attrs' children

object :: [(String, String)] -> [Node] -> Node
object attrs children = NodeElement (element "o" attrs children)

expression :: Expression -> XmirContext -> IO (String, [Node])
expression ExXi _ = pure (printExpression ExXi, [])
expression ExRoot _ = pure (printExpression ExRoot, [])
expression ExTermination _ = pure ("⊥", [])
expression (ExFormation bds) ctx = do
  nested <- nestedBindings bds ctx
  pure ("", nested)
expression dispatch@(ExDispatch _ attr) _
  | metaAttribute attr = throwIO (UnsupportedExpression dispatch)
expression (ExDispatch expr attr) ctx = do
  (base, children) <- expression expr ctx
  let attr' = printAttribute attr
  case base of
    [] -> pure ('.' : attr', [object [] children])
    ch : _ ->
      if ch == '.' || not (null children)
        then pure ('.' : attr', [object [("base", base)] children])
        else pure (base ++ ('.' : attr'), children)
expression (DataNumber bytes) XmirContext{..} =
  let bts =
        object
          [("as", "φ"), ("base", "Φ.bytes")]
          [object [("as", "φ")] [NodeContent (T.pack (printBytes bytes))]]
   in pure
        ( "Φ.number"
        , if _omitComments || btsSize bytes /= 8
            then [bts]
            else
              [ NodeComment (T.pack (show (btsToNum bytes)))
              , bts
              ]
        )
expression (DataString bytes) XmirContext{..} =
  let bts =
        object
          [("as", "φ"), ("base", "Φ.bytes")]
          [object [("as", "φ")] [NodeContent (T.pack (printBytes bytes))]]
   in pure
        ( "Φ.string"
        , if _omitComments || not (btsIsUtf8 bytes)
            then [bts]
            else
              [ NodeComment (T.pack ('"' : btsToStr bytes ++ "\""))
              , bts
              ]
        )
expression app@(ExApplication expr (ArTau AtRho _)) ctx@XmirContext{..}
  | _hideRho = expression expr ctx
  | otherwise = throwIO (UnsupportedExpression app)
expression app@(ExApplication _ (ArTau attr _)) _
  | metaAttribute attr = throwIO (UnsupportedExpression app)
expression app@(ExApplication expr arg) ctx = do
  (base, children) <- expression expr ctx
  when (null base) (throwIO (UnsupportedExpression app))
  (base', children') <- expression texpr ctx
  let attrs =
        if null base'
          then [("as", as)]
          else [("as", as), ("base", base')]
  pure (base, children ++ [object attrs children'])
  where
    (as, texpr) = case arg of
      ArTau attr value -> (printAttribute attr, value)
expression expr _ = throwIO (UnsupportedExpression expr)

metaAttribute :: Attribute -> Bool
metaAttribute (AtMeta _) = True
metaAttribute (AtAny _) = True
metaAttribute _ = False

formationBinding :: Binding -> XmirContext -> IO (Maybe Node)
formationBinding (BiTau (AtLabel label) expr) ctx = Just <$> namedBinding (T.unpack label) expr ctx
formationBinding (BiTau AtRho expr) ctx = Just <$> namedBinding (show AtRho) expr ctx
formationBinding (BiTau AtPhi expr) ctx = Just <$> namedBinding (show AtPhi) expr ctx
formationBinding (BiDelta bytes) _ = pure (Just (NodeContent (T.pack (printBytes bytes))))
formationBinding (BiLambda (Function name)) XmirContext{..} =
  pure
    ( Just
        ( object
            (maybe [] (\atom -> [("atom", atom)]) (M.lookup name _atoms) ++ [("name", show AtLambda)])
            [NodeContent name]
        )
    )
formationBinding (BiLambda (FnSymbol idx)) _ = pure (Just (object [("name", show AtLambda)] [NodeContent (T.pack ('𝜎' : show idx))]))
formationBinding (BiVoid AtRho) _ = pure (Just (object [("name", show AtRho), ("base", "∅")] []))
formationBinding (BiVoid AtPhi) _ = pure (Just (object [("name", show AtPhi), ("base", "∅")] []))
formationBinding (BiVoid (AtLabel label)) _ = pure (Just (object [("name", T.unpack label), ("base", "∅")] []))
formationBinding binding _ = throwIO (UnsupportedBinding binding)

namedBinding :: String -> Expression -> XmirContext -> IO Node
namedBinding name (ExFormation bds) ctx = object [("name", name)] <$> nestedBindings bds ctx
namedBinding name expr ctx = do
  (base, children) <- expression expr ctx
  pure (object [("name", name), ("base", base)] children)

nestedBindings :: [Binding] -> XmirContext -> IO [Node]
nestedBindings bds ctx@XmirContext{..} = catMaybes <$> mapM (\bd -> fmap (typed bd) <$> formationBinding bd ctx) bds'
  where
    typed :: Binding -> Node -> Node
    typed (BiVoid (AtLabel label)) (NodeElement (Element name attrs kids)) =
      NodeElement
        ( Element
            name
            ( M.union
                attrs
                ( M.fromList
                    [ (toName key, T.pack value)
                    | fn <- lambda
                    , key <- ["type", "args"]
                    , Just value <- [M.lookup (voidKey fn label key) _atoms]
                    ]
                )
            )
            kids
        )
    typed _ node = node
    lambda :: [T.Text]
    lambda = [fn | BiLambda (Function fn) <- bds]
    bds' :: [Binding]
    bds' = if _hideRho then filter (not . isRho) bds else bds
    isRho :: Binding -> Bool
    isRho (BiTau AtRho _) = True
    isRho (BiVoid AtRho) = True
    isRho _ = False

expressionToXMIR :: Expression -> XmirContext -> IO Document
expressionToXMIR expr@(ExFormation bds) ctx
  | [BiTau (AtLabel _) arg] <- withoutVoidRho bds = case arg of
      ExFormation _ -> programToXMIR expr ctx
      ExApplication _ _ -> programToXMIR expr ctx
      ExDispatch _ _ -> programToXMIR expr ctx
      ExRoot -> programToXMIR expr ctx
      ExTermination -> programToXMIR expr ctx
      ExXi -> programToXMIR expr ctx
      _ -> throwIO (UnsupportedTopExpression expr)
expressionToXMIR expr@(ExFormation bds) ctx =
  documentWith ctx [] expr rootNodes
  where
    rootNodes :: IO [Node]
    rootNodes = do
      roots <- nestedBindings bds ctx
      unless (any isElement roots) (throwIO (UnsupportedTopExpression expr))
      pure [object [] roots]
    isElement :: Node -> Bool
    isElement (NodeElement _) = True
    isElement _ = False
expressionToXMIR expr _ = throwIO (UnsupportedTopExpression expr)

withoutVoidRho :: [Binding] -> [Binding]
withoutVoidRho = filter (/= BiVoid AtRho)

programToXMIR :: Expression -> XmirContext -> IO Document
programToXMIR expr ctx = do
  (pckg, expr') <- getPackage expr
  documentWith ctx pckg expr (rootNodes expr' ctx)
  where
    getPackage :: Expression -> IO ([String], Expression)
    getPackage ex@(ExFormation bds) = case withoutVoidRho bds of
      [BiTau (AtLabel label) inner@(ExFormation inner')] | packaged inner' -> nested label inner
      [BiTau (AtLabel label) inner@(ExFormation inner'), BiLambda (Function "Package")] | packaged inner' -> nested label inner
      [BiTau at body, BiLambda (Function "Package")] -> pure ([], ExFormation [BiTau at body])
      [bd] -> pure ([], ExFormation [bd])
      _ -> unpackaged ex
    getPackage ex = unpackaged ex
    nested :: T.Text -> Expression -> IO ([String], Expression)
    nested label inner = do
      (pckg, expr') <- getPackage inner
      pure (T.unpack label : pckg, expr')
    packaged :: [Binding] -> Bool
    packaged bds = case withoutVoidRho bds of
      [_, BiLambda (Function "Package")] -> True
      _ -> False
    unpackaged :: Expression -> IO ([String], Expression)
    unpackaged ex =
      throwIO
        (userError (printf "Can't extract package from given expression:\n %s" (printExpression ex)))
    rootNodes :: Expression -> XmirContext -> IO [Node]
    rootNodes (ExFormation [bd]) c = nestedBindings [bd] c
    rootNodes ex _ = throwIO (UnsupportedExpression ex)

documentWith :: XmirContext -> [String] -> Expression -> IO [Node] -> IO Document
documentWith XmirContext{..} pckg expr rootsIO = do
  started <- getCurrentTime
  roots <- rootsIO
  now <- getCurrentTime
  let text = _listing expr
      listing =
        if _omitListing
          then T.pack (show (length (lines text)) ++ " line(s)")
          else T.replace "\xFFFE" "\\uFFFE" (T.replace "\xFFFF" "\\uFFFF" (T.pack text))
      listing' = NodeElement (element "listing" [] [NodeContent listing])
      metas = metasWithPackage (intercalate "." pckg)
      ms :: Int
      ms = round (diffUTCTime now started * 1000)
      revisionAttr = [("revision", gitRevision) | gitRevision /= "UNKNOWN"]
      attrs =
        [ ("author", "phino")
        , ("dob", formatTime defaultTimeLocale "%Y-%m-%dT%H:%M:%S" now)
        , ("ms", show ms)
        , ("time", xmirTime now)
        , ("version", showVersion version)
        , ("xmlns:xsi", "http://www.w3.org/2001/XMLSchema-instance")
        ,
          ( "xsi:noNamespaceSchemaLocation"
          , "https://raw.githubusercontent.com/objectionary/eo/refs/heads/gh-pages/XMIR.xsd"
          )
        ]
          <> revisionAttr
  pure
    ( Document
        (Prologue [] Nothing [])
        ( element
            "object"
            attrs
            ( if null pckg
                then [listing'] <> roots
                else [listing', metas] <> roots
            )
        )
        []
    )
  where
    metasWithPackage :: String -> Node
    metasWithPackage package =
      NodeElement
        ( element
            "metas"
            []
            [ NodeElement
                ( element
                    "meta"
                    []
                    [ NodeElement (element "head" [] [NodeContent (T.pack "package")])
                    , NodeElement (element "tail" [] [NodeContent (T.pack package)])
                    , NodeElement (element "part" [] [NodeContent (T.pack package)])
                    ]
                )
            ]
        )

xmirTime :: UTCTime -> String
xmirTime stamp =
  formatTime defaultTimeLocale "%Y-%m-%dT%H:%M:%S" stamp
    ++ printf ".%09dZ" ((diffTimeToPicoseconds (utctDayTime stamp) `div` 1_000) `mod` 1_000_000_000)

renameAtoms :: [(T.Text, T.Text)] -> XmirContext -> XmirContext
renameAtoms renames ctx@XmirContext{..} =
  ctx
    { _atoms =
        M.fromList
          [ (new <> rest, atom)
          | (old, new) <- renames
          , (key, atom) <- M.toList _atoms
          , Just rest <- [owned old key]
          ]
    }
  where
    owned :: T.Text -> T.Text -> Maybe T.Text
    owned old key =
      T.stripPrefix old key >>= \rest -> if T.null rest || T.isPrefixOf "." rest then Just rest else Nothing

voidKey :: T.Text -> T.Text -> String -> T.Text
voidKey fn label key = fn <> "." <> label <> "@" <> T.pack key

escapeXML :: String -> String
escapeXML = concatMap escapeChar
  where
    escapeChar :: Char -> String
    escapeChar '&' = "&amp;"
    escapeChar '<' = "&lt;"
    escapeChar '>' = "&gt;"
    escapeChar '"' = "&quot;"
    escapeChar '\'' = "&apos;"
    escapeChar ch = [ch]

escapeXMLText :: String -> String
escapeXMLText = concatMap escapeChar
  where
    escapeChar :: Char -> String
    escapeChar '&' = "&amp;"
    escapeChar '<' = "&lt;"
    escapeChar '>' = "&gt;"
    escapeChar ch = [ch]

indent :: Int -> TB.Builder
indent n = TB.fromText (T.replicate n (T.pack "  "))

newline' :: Bool -> TB.Builder
newline' True = newline
newline' False = ""

newline :: TB.Builder
newline = TB.fromString "\n"

printElement :: Int -> Element -> Bool -> TB.Builder
printElement indentLevel (Element name attrs nodes) eol
  | null nodes =
      indent indentLevel
        <> TB.fromString "<"
        <> TB.fromText (nameLocalName name)
        <> attrsText
        <> TB.fromString "/>"
        <> newline' eol
  | all isTextNode nodes =
      indent indentLevel
        <> TB.fromString "<"
        <> TB.fromText (nameLocalName name)
        <> attrsText
        <> TB.fromString ">"
        <> mconcat (map printRawText nodes)
        <> TB.fromString "</"
        <> TB.fromText (nameLocalName name)
        <> TB.fromString ">"
        <> newline' eol
  | otherwise =
      indent indentLevel
        <> TB.fromString "<"
        <> TB.fromText (nameLocalName name)
        <> attrsText
        <> TB.fromString ">"
        <> newline
        <> mconcat (map (printNode (indentLevel + 1)) nodes)
        <> indent indentLevel
        <> TB.fromString "</"
        <> TB.fromText (nameLocalName name)
        <> TB.fromString ">"
        <> newline' eol
  where
    attrsText =
      mconcat
        [ TB.fromString " "
            <> TB.fromText (nameLocalName k)
            <> TB.fromString "=\""
            <> TB.fromText (T.pack (escapeXML (T.unpack v)))
            <> TB.fromString "\""
        | (k, v) <- M.toList attrs
        ]

    isTextNode (NodeContent _) = True
    isTextNode _ = False

    printRawText (NodeContent t) = TB.fromString (escapeXMLText (T.unpack t))
    printRawText _ = mempty

printNode :: Int -> Node -> TB.Builder
printNode _ (NodeContent t) = TB.fromString (escapeXMLText (T.unpack t))
printNode i (NodeElement e) = printElement i e True
printNode i (NodeComment t) =
  indent i
    <> TB.fromString "<!-- "
    <> TB.fromText (T.replace "--" "&#45;&#45;" t)
    <> TB.fromString " -->"
    <> newline
printNode _ _ = mempty

printXMIR :: Document -> String
printXMIR (Document _ root _) =
  TL.unpack
    ( TB.toLazyText
        ( TB.fromString "<?xml version=\"1.0\" encoding=\"UTF-8\"?>"
            <> newline
            <> printElement 0 root False
        )
    )

parseXMIR :: String -> Either String Document
parseXMIR xmir = case parseText def (TL.pack xmir) of
  Right doc -> Right doc
  Left err -> Left (displayException err)

parseXMIRThrows :: String -> IO Document
parseXMIRThrows xmir = orThrow CouldNotParseXMIR (parseXMIR xmir)

strayNodes :: C.Cursor -> [Node]
strayNodes doc = filter bad (map C.node (C.child doc))
  where
    bad :: Node -> Bool
    bad (NodeInstruction _) = True
    bad (NodeContent t) = not (T.null (T.strip t))
    bad _ = False

xmirToPhi :: Document -> IO Expression
xmirToPhi xmir =
  let doc = C.fromDocument xmir
      derived = derivedNames xmir
   in case C.node doc of
        NodeElement el
          | nameLocalName (elementName el) == "object" -> do
              unless
                (null (strayNodes doc))
                (throwIO (InvalidXMIRFormat "No processing instructions or bare text are allowed in <object>" doc))
              o <- case doc C.$/ C.element (toName "o") of
                [single] -> pure single
                _ -> throwIO (InvalidXMIRFormat "Expected single <o> element in <object>" doc)
              let packages =
                    [ meta
                    | meta <- doc C.$/ C.element (toName "metas") C.&/ C.element (toName "meta")
                    , let heads = meta C.$/ C.element (toName "head") C.&/ C.content
                    , heads == ["package"]
                    ]
              when
                (length packages > 1)
                (throwIO (InvalidXMIRFormat "A <metas> can hold only one package meta" doc))
              let pckg =
                    [ T.unpack t
                    | meta <- packages
                    , tail' <- meta C.$/ C.element (toName "tail") C.&/ C.content
                    , t <- T.splitOn "." (T.strip tail')
                    ]
              mapM_ (`toAttr` doc) pckg
              if bareRoot o
                then
                  if null pckg
                    then xmirToFormation derived o []
                    else throwIO (InvalidXMIRFormat "A <object> with <metas> package must hold a named <o>" doc)
                else
                  if null pckg
                    then do
                      bd <- xmirToFormationBinding derived o []
                      pure (ExFormation [bd])
                    else do
                      obj <- xmirToFormationBinding derived o []
                      let bd =
                            foldr
                              (\part acc -> BiTau (AtLabel (T.pack part)) (ExFormation [acc, BiLambda (Function "Package")]))
                              obj
                              pckg
                      pure (ExFormation [bd])
          | otherwise -> throwIO (InvalidXMIRFormat "Expected single <object> element" doc)
        _ -> throwIO (InvalidXMIRFormat "NodeElement is expected as root element" doc)

bareRoot :: C.Cursor -> Bool
bareRoot o = not (any (`hasAttr` o) ["name", "base", "as"])

xmirToFormationBinding :: Derived -> C.Cursor -> [String] -> IO Binding
xmirToFormationBinding derived cur fqn
  | not (hasAttr "name" cur) =
      throwIO (InvalidXMIRFormat "Formation children must have @name attribute" cur)
  | not (hasAttr "base" cur) = do
      name <- getAttr "name" cur
      case name of
        "λ" -> BiLambda <$> lambdaName derived cur fqn
        "φ" -> BiTau AtPhi <$> xmirToFormation derived cur (name : fqn)
        "ρ" -> BiTau AtRho <$> xmirToFormation derived cur (name : fqn)
        _ -> toAttr name cur >>= \attr -> BiTau attr <$> xmirToFormation derived cur (name : fqn)
  | otherwise = do
      name <- getAttr "name" cur
      base <- getAttr "base" cur
      attr <- case name of
        "φ" -> pure AtPhi
        "ρ" -> pure AtRho
        _ -> toAttr name cur
      case base of
        "∅" -> do
          when (hasText cur || not (null (cur C.$/ C.element (toName "o")))) $
            throwIO (InvalidXMIRFormat "A void binding can't contain text or child objects" cur)
          pure (BiVoid attr)
        _ -> do
          expr <- xmirToExpression derived cur fqn
          pure (BiTau attr expr)

type Derived = M.Map [Int] T.Text

position :: C.Cursor -> [Int]
position cur = map (length . C.precedingSibling) (cur : C.ancestor cur)

lambdaName :: Derived -> C.Cursor -> [String] -> IO Function
lambdaName derived cur fqn
  | not (T.null name) =
      case T.unpack name of
        ('𝜎' : digits@(first : _))
          | all isDigit digits && first /= '0' && (read digits :: Integer) <= toInteger (maxBound :: Int) ->
              pure (FnSymbol (read digits))
        text | grammatical text -> pure (Function name)
        _ ->
          throwIO
            ( InvalidXMIRFormat
                ( printf
                    "The λ name '%s' is neither a function name nor a symbol the phi grammar reads"
                    (T.unpack name)
                )
                cur
            )
  | otherwise = pure (Function (M.findWithDefault (spelled fqn) (position cur) derived))
  where
    name = trimmed cur
    grammatical :: String -> Bool
    grammatical (first : rest) = isAsciiUpper first && all (\ch -> isDigit ch || isAsciiLower ch || ch == '_' || ch == 'φ') rest
    grammatical [] = False

spelled :: [String] -> T.Text
spelled fqn = T.pack (intercalate "_" ("L" : map (map spell) (reverse fqn)))
  where
    spell :: Char -> Char
    spell ch = if isDigit ch || isAsciiLower ch || ch == '_' || ch == 'φ' then ch else '_'

derivedNames :: Document -> Derived
derivedNames xmir = snd (foldl assign (map trimmed explicit, M.empty) markers)
  where
    (explicit, markers) =
      partition
        hasText
        (C.fromDocument xmir C.$// C.element (toName "o") C.>=> C.attributeIs (toName "name") "λ")
    bases :: [T.Text]
    bases = map (spelled . lambdaPath) markers
    assign :: ([T.Text], Derived) -> C.Cursor -> ([T.Text], Derived)
    assign (used, names) cur =
      let base = spelled (lambdaPath cur)
          name =
            fromMaybe
              base
              ( find
                  (\candidate -> candidate `notElem` used && (candidate == base || candidate `notElem` bases))
                  (base : [base <> T.pack ('_' : show n) | n <- [2 :: Int ..]])
              )
       in (name : used, M.insert (position cur) name names)

lambdaPath :: C.Cursor -> [String]
lambdaPath cur =
  [ T.unpack label
  | enclosing <- cur C.$| (C.ancestor C.>=> C.element (toName "o"))
  , not (hasAttr "base" enclosing)
  , not (hasAttr "as" enclosing)
  , label <- C.attribute (toName "name") enclosing
  ]

xmirAtoms :: Document -> IO Atoms
xmirAtoms xmir = M.fromList . concat <$> mapM entries markers
  where
    markers :: [C.Cursor]
    markers =
      C.fromDocument xmir
        C.$// C.element (toName "o")
        C.>=> C.attributeIs (toName "name") "λ"
    derived :: Derived
    derived = derivedNames xmir
    entries :: C.Cursor -> IO [(T.Text, String)]
    entries cur = do
      function <- lambdaName derived cur (lambdaPath cur)
      case function of
        Function name -> described cur name
        _ -> pure []
    described :: C.Cursor -> T.Text -> IO [(T.Text, String)]
    described cur name = do
      atom <- if hasAttr "atom" cur then (\value -> [(name, value)]) <$> getAttr "atom" cur else pure []
      pure
        ( atom
            ++ [ (voidKey name label key, T.unpack value)
               | void <-
                   (C.parent C.>=> C.child C.>=> C.element (toName "o") C.>=> C.attributeIs (toName "base") "∅") cur
               , label <- C.attribute (toName "name") void
               , key <- ["type", "args"]
               , value <- C.attribute (toName key) void
               ]
        )

xmirToFormation :: Derived -> C.Cursor -> [String] -> IO Expression
xmirToFormation derived cur fqn = do
  bds <-
    concat
      <$> mapM binding (groupBy (\left right -> not (nested left) && not (nested right)) (C.child cur))
  ExFormation <$> uniqueBindings' bds
  where
    nested :: C.Cursor -> Bool
    nested node = not (null (C.element (toName "o") node))
    binding :: [C.Cursor] -> IO [Binding]
    binding [node] | nested node = pure <$> xmirToFormationBinding derived node fqn
    binding nodes
      | T.null text = pure []
      | otherwise = case parseBytes (T.unpack text) of
          Right BtMeta{} -> invalid
          Right BtAny{} -> invalid
          Right bytes -> pure [BiDelta bytes]
          Left _ -> invalid
      where
        text :: T.Text
        text = T.strip (T.concat [content | NodeContent content <- map C.node nodes])
        invalid :: IO [Binding]
        invalid =
          throwIO
            (InvalidXMIRFormat (printf "The data '%s' is not a sequence of bytes, such as '01-AB'" text) cur)

xmirToExpression :: Derived -> C.Cursor -> [String] -> IO Expression
xmirToExpression derived cur fqn
  | hasAttr "base" cur = do
      base <- getAttr "base" cur
      when (hasText cur) (throwIO (baseText cur))
      case base of
        '.' : rest ->
          if null rest
            then throwIO (InvalidXMIRFormat "The @base attribute can't be just '.'" cur)
            else
              let args = cur C.$/ C.element (toName "o")
               in case args of
                    [] ->
                      throwIO (InvalidXMIRFormat (printf "Element with @base='%s' must have at least one child" base) cur)
                    arg : args' -> do
                      expr <- xmirToExpression derived arg fqn
                      attr <- toAttr rest cur
                      let disp = ExDispatch expr attr
                      xmirToApplication derived disp args' fqn
        "ξ" -> xmirToApplication derived ExXi (cur C.$/ C.element (toName "o")) fqn
        "Φ" -> xmirToApplication derived ExRoot (cur C.$/ C.element (toName "o")) fqn
        "⊥" -> xmirToApplication derived ExTermination (cur C.$/ C.element (toName "o")) fqn
        '⊥' : '.' : rest -> xmirToExpression' ExTermination "⊥" rest cur fqn
        'Φ' : '.' : rest -> xmirToExpression' ExRoot "Φ" rest cur fqn
        'ξ' : '.' : rest -> xmirToExpression' ExXi "ξ" rest cur fqn
        _ ->
          throwIO
            (InvalidXMIRFormat "The @base attribute must be either ['∅'|'Φ'] or start with ['Φ.'|'ξ.'|'.']" cur)
  | otherwise = xmirToFormation derived cur fqn
  where
    xmirToExpression' :: Expression -> String -> String -> C.Cursor -> [String] -> IO Expression
    xmirToExpression' start symbol rst c names =
      if null rst
        then throwIO (InvalidXMIRFormat (printf "The @base='%s.' is illegal in XMIR" symbol) c)
        else do
          head' <-
            foldlM
              (\acc part -> ExDispatch acc <$> toAttr (T.unpack part) c)
              start
              (T.splitOn "." (T.pack rst))
          xmirToApplication derived head' (c C.$/ C.element (toName "o")) names

xmirToApplication :: Derived -> Expression -> [C.Cursor] -> [String] -> IO Expression
xmirToApplication _ expr [] _ = pure expr
xmirToApplication derived expr (arg : args) fqn = do
  app <- applied
  xmirToApplication derived app args fqn
  where
    applied :: IO Expression
    applied
      | hasAttr "name" arg =
          throwIO (InvalidXMIRFormat "Application argument can't have @name attribute" arg)
      | hasAttr "base" arg && hasText arg = throwIO (baseText arg)
      | not (hasAttr "base" arg) = do
          key <- asToKey arg
          ExApplication expr . ArTau key <$> xmirToFormation derived arg fqn
      | otherwise = do
          key <- asToKey arg
          ExApplication expr . ArTau key <$> xmirToExpression derived arg fqn
    asToKey :: C.Cursor -> IO Attribute
    asToKey cur
      | hasAttr "as" cur = do
          as <- getAttr "as" cur
          case as of
            'α' : _ ->
              throwIO
                ( InvalidXMIRFormat
                    ( printf
                        "The positional @as='%s' is not supported, since an application argument is given by the name of the attribute it goes to"
                        as
                    )
                    cur
                )
            "ρ" -> throwIO (InvalidXMIRFormat "The 'ρ' in @as attribute is illegal in XMIR" cur)
            _ -> toAttr as cur
      | otherwise =
          throwIO
            ( InvalidXMIRFormat
                "Application argument must have @as attribute, since a positional argument is not supported"
                cur
            )

toAttr :: String -> C.Cursor -> IO Attribute
toAttr attr cur = case attr of
  "φ" -> pure AtPhi
  "ρ" -> pure AtRho
  ch : _
    | ch `notElem` ['a' .. 'z'] ->
        throwIO (InvalidXMIRFormat (printf "The attribute '%s' must start with ['a'..'z']" attr) cur)
    | '.' `elem` attr -> throwIO (InvalidXMIRFormat "Attribute can't contain dots" cur)
    | parseAttribute attr /= Right (AtLabel (T.pack attr)) ->
        throwIO
          (InvalidXMIRFormat (printf "The attribute '%s' is not a label the phi grammar reads" attr) cur)
    | otherwise -> pure (AtLabel (T.pack attr))
  _ -> throwIO (InvalidXMIRFormat (printf "Invalid attribute given: %s" attr) cur)

hasAttr :: String -> C.Cursor -> Bool
hasAttr key cur = not (null (C.attribute (toName key) cur))

getAttr :: String -> C.Cursor -> IO String
getAttr key cur =
  let attrs = C.attribute (toName key) cur
   in case attrs of
        [] -> throwIO (InvalidXMIRFormat (printf "Couldn't find attribute '%s'" key) cur)
        at : _ ->
          let attr = T.unpack at
           in if null attr
                then throwIO (InvalidXMIRFormat (printf "The attribute '%s' is not expected to be empty" key) cur)
                else pure attr

baseText :: C.Cursor -> XMIRException
baseText = InvalidXMIRFormat "It's illegal in XMIR to have @base and text() at the same time"

hasText :: C.Cursor -> Bool
hasText = not . T.null . trimmed

trimmed :: C.Cursor -> T.Text
trimmed cur = T.strip (T.concat (cur C.$/ C.content))
