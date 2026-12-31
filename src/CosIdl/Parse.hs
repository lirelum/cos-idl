{-# LANGUAGE OverloadedStrings #-}

-- | Megaparsec-based parser for @.cos@ surface syntax.
-- Comments can contain arbitrary UTF-8; tokens are ASCII.
module CosIdl.Parse
    ( parseModule
    ) where

import Control.Monad (void, when)
import CosIdl.Model
import Data.Char (isAlpha, isAlphaNum, isAscii, isDigit)
import Data.List (intercalate, sortOn)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NE
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import Data.Void (Void)
import Data.Word (Word32)
import Text.Megaparsec
import Text.Megaparsec.Char
import qualified Text.Megaparsec.Char.Lexer as L

type Parser = Parsec Void Text

ownerFacetBadge :: Word64Like
ownerFacetBadge = 1

type Word64Like = Word32

sc :: Parser ()
sc = L.space space1 (L.skipLineComment "//") empty

lexeme :: Parser a -> Parser a
lexeme = L.lexeme sc

symbol :: Text -> Parser Text
symbol = L.symbol sc

colon :: Parser ()
colon = void $ lexeme $ try (char ':' <* notFollowedBy (char ':'))

doubleColon :: Parser ()
doubleColon = void $ symbol "::"

arrow :: Parser ()
arrow = void $ symbol "->"

minus :: Parser ()
minus = void $ lexeme $ try (char '-' <* notFollowedBy (char '>'))

reservedIdents :: [String]
reservedIdents = ["_", "self", "Self", "super", "crate"]

pIdent :: Parser String
pIdent = lexeme $ try $ do
    c <- satisfy (\ch -> (isAlpha ch && isAscii ch) || ch == '_') <?> "an identifier"
    rest <- takeWhileP Nothing (\ch -> (isAlphaNum ch && isAscii ch) || ch == '_')
    let name = c : T.unpack rest
    when ("__" `T.isPrefixOf` T.pack name || name `elem` reservedIdents) $
        fail ("reserved identifier " ++ show name)
    pure name

pKeyword :: Text -> Parser ()
pKeyword kw = lexeme $ try $ do
    _ <- string kw
    notFollowedBy (satisfy (\ch -> (isAlphaNum ch && isAscii ch) || ch == '_'))

pInteger :: Parser Integer
pInteger = lexeme $ try $ do
    digits <- takeWhile1P (Just "an in-range decimal integer") isDigit
    notFollowedBy (satisfy (\ch -> (isAlphaNum ch && isAscii ch) || ch == '_'))
    pure (read (T.unpack digits))

pWord32 :: Parser Word32
pWord32 = do
    n <- pInteger
    if n > fromIntegral (maxBound :: Word32)
        then fail "integer out of u32 range"
        else pure (fromIntegral n)

pList :: Text -> Parser a -> Parser [a]
pList end pItem = do
    done <- optional (symbol end)
    case done of
        Just _ -> pure []
        Nothing -> go []
  where
    go acc = do
        x <- pItem
        let acc' = x : acc
        comma <- optional (symbol ",")
        case comma of
            Nothing -> do
                _ <- symbol end
                pure (reverse acc')
            Just _ -> do
                done <- optional (symbol end)
                case done of
                    Just _ -> pure (reverse acc')
                    Nothing -> go acc'

pType :: Parser Type
pType = do
    name <- pIdent
    case name of
        "void" -> pure TVoid
        "bool" -> pure TBool
        "u32" -> pure TU32
        "i32" -> pure TI32
        "u64" -> pure TU64
        "u128" -> pure TU128
        "SchemaHash" -> pure TSchemaHash
        "bytes" -> pure TBytes
        "cap" -> do
            mAngle <- optional (symbol "<")
            case mAngle of
                Just _ -> do
                    target <- pIdent
                    _ <- symbol ">"
                    pure (TCap (Just target))
                Nothing -> pure (TCap Nothing)
        _ -> pure (TNamed name)

pField :: Parser Field
pField = do
    name <- pIdent
    colon
    Field name <$> pType

formatLoc :: SourcePos -> String
formatLoc pos =
    sourceName pos
        ++ ":"
        ++ show (unPos (sourceLine pos))
        ++ ":"
        ++ show (unPos (sourceColumn pos))

pDecl :: Parser Decl
pDecl = do
    pos <- getSourcePos
    let loc = formatLoc pos
    kw <- pIdent
    name <- pIdent
    kind <- case kw of
        "opaque" -> do
            _ <- symbol ";"
            pure KOpaque
        "const" -> do
            colon
            ty <- pType
            _ <- symbol "="
            neg <- optional minus
            val <- pInteger
            _ <- symbol ";"
            let signedVal = case neg of
                    Just _ -> negate val
                    Nothing -> val
            pure (KConst ty signedVal)
        "enum" -> do
            colon
            pKeyword "u32"
            _ <- symbol "{"
            variants <- pList "}" $ do
                vName <- pIdent
                _ <- symbol "="
                vVal <- pWord32
                pure (vName, vVal)
            pure (KEnum variants)
        "struct" -> do
            _ <- symbol "{"
            KStruct <$> pList "}" pField
        "interface" -> do
            _ <- symbol "{"
            methods <- manyTill pMethod (symbol "}")
            pure (KInterface (sortOn methodOrdinal methods))
        "object" -> do
            _ <- symbol "{"
            facets <- goFacets (fromIntegral ownerFacetBadge + 1)
            pure (KObject facets)
        "process" -> do
            _ <- symbol "{"
            slots <- manyTill (pSlot loc) (symbol "}")
            pure (KProcess slots)
        "passive" -> do
            _ <- symbol "{"
            pKeyword "interface"
            iface <- pIdent
            _ <- symbol ";"
            _ <- symbol "}"
            pure (KPassive iface)
        _ -> fail ("unknown declaration '" ++ kw ++ "'")
    pure (Decl name kind loc)
  where
    pMethod = do
        ordId <- pWord32
        colon
        mName <- pIdent
        _ <- symbol "("
        params <- pList ")" pField
        arrow
        ret <- pType
        _ <- symbol ";"
        pure (Method ordId mName params ret)

    goFacets badge = do
        done <- optional (symbol "}")
        case done of
            Just _ -> pure []
            Nothing -> do
                pKeyword "facet"
                fName <- pIdent
                colon
                iface <- pIdent
                mBracket <- optional (symbol "[")
                roles <- case mBracket of
                    Just _ -> do
                        n <- pWord32
                        _ <- symbol "]"
                        pure n
                    Nothing -> pure 1
                _ <- symbol ";"
                rest <- goFacets (badge + fromIntegral roles)
                pure (Facet fName iface roles badge False : rest)

    pSlot loc = do
        pKeyword "slot"
        idx <- pWord32
        Field sName ty <- pField
        iface <- case ty of
            TCap (Just i) -> pure i
            _ -> fail (loc ++ ": slot " ++ sName ++ " requires cap<Interface>")
        _ <- symbol ";"
        pure (Slot idx sName iface)

pImport :: Parser [(String, String)]
pImport = do
    pKeyword "use"
    layer <- pIdent
    doubleColon
    modName <- pIdent
    doubleColon
    let fullMod = layer ++ "::" ++ modName
    mBrace <- optional (symbol "{")
    names <- case mBrace of
        Just _ -> pList "}" pIdent
        Nothing -> (: []) <$> pIdent
    when (null names) $
        fail "expected at least one import"
    _ <- symbol ";"
    pure [(fullMod, n) | n <- names]

pModule :: String -> Parser Module
pModule path = do
    sc
    imports <- concat <$> many pImport
    decls <- many pDecl
    eof
    pure (Module path imports decls)

parseModule :: String -> Text -> Either String Module
parseModule path source =
    let file = "idl/" ++ T.unpack (T.replace "::" "/" (T.pack path)) ++ ".cos"
     in case runParser (pModule path) file source of
            Left err -> Left (formatParseError err)
            Right m -> Right m

formatParseError :: ParseErrorBundle Text Void -> String
formatParseError bundle =
    let err :| _ = bundleErrors bundle
        (_, pos) = reachOffset (errorOffset err) (bundlePosState bundle)
        loc = formatLoc (pstateSourcePos pos)
        detail = case err of
            TrivialError _ mUnexpected expectedSet ->
                let expStr =
                        if Set.null expectedSet
                            then "valid token"
                            else intercalate " or " (map renderErrorItem (Set.toList expectedSet))
                    unexpStr = maybe "end of input" renderErrorItem mUnexpected
                 in "expected " ++ expStr ++ ", found " ++ unexpStr ++ " instead"
            FancyError _ _ ->
                initLastNewline (parseErrorTextPretty err)
     in loc ++ ": " ++ detail
  where
    renderErrorItem (Tokens ts) = show (NE.toList ts)
    renderErrorItem (Label lbl) = NE.toList lbl
    renderErrorItem EndOfInput = "end of input"
    renderErrorItem _ = "indentation"

    initLastNewline s = case reverse s of
        ('\n' : rest) -> reverse rest
        _ -> s
