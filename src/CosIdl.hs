-- | Host-side compiler for the language-independent capability OS schema.
module CosIdl
    ( module CosIdl.Model
    , snake
    , ownerFacetBadge
    , maxInlinePayload
    , moduleStem
    , parseSchema
    , schemaDecl
    , schemaModule
    , schemaDescriptor
    , schemaHash
    ) where

import Control.Monad (unless)
import qualified Data.ByteString.Char8 as BS8
import Data.Char (isAsciiLower, isDigit)
import Data.List (find, intercalate, sort, sortOn)
import qualified Data.Text as T
import CosIdl.Hash (schemaHash128)
import CosIdl.Model
import CosIdl.Parse (parseModule)
import CosIdl.Validate (maxInlinePayload, ownerFacetBadge, snake, validate)

moduleStem :: Module -> String
moduleStem m = map (\c -> if c == ':' then '_' else c) (replacePair (modPath m))
  where
    replacePair [] = []
    replacePair (':' : ':' : rest) = '_' : replacePair rest
    replacePair (c : rest) = c : replacePair rest

validLayer :: String -> Bool
validLayer l = l `elem` ["internal", "core", "drivers", "formats", "apps"]

validModName :: String -> Bool
validModName [] = False
validModName (c : cs) =
    isAsciiLower c && all (\ch -> isAsciiLower ch || isDigit ch || ch == '_') cs

splitModulePath :: String -> Maybe (String, String)
splitModulePath s = case break (== ':') s of
    (layer, ':' : ':' : name) -> Just (layer, name)
    _ -> Nothing

parseSchema :: [(String, T.Text)] -> Either String Schema
parseSchema sources = do
    mods <- mapM parseOne sources
    validate (Schema (sortOn modPath mods))
  where
    parseOne (path, src) = do
        (layer, name) <- case splitModulePath path of
            Just pair -> Right pair
            Nothing -> Left ("invalid module path " ++ path)
        unless (validLayer layer && validModName name) $
            Left ("invalid module path " ++ path)
        parseModule path src

schemaDecl :: Schema -> String -> Decl
schemaDecl (Schema mods) name =
    case find (\d -> declName d == name) (concatMap modDecls mods) of
        Just d -> d
        Nothing -> error ("resolved declaration: " ++ name)

schemaModule :: Schema -> String -> Maybe Module
schemaModule (Schema mods) path = find (\m -> modPath m == path) mods

typeToken :: Schema -> Type -> String
typeToken schema ty = case ty of
    TVoid -> "void"
    TBool -> "bool"
    TU32 -> "u32"
    TI32 -> "i32"
    TU64 -> "u64"
    TU128 -> "u128"
    TSchemaHash -> "SchemaHash"
    TBytes -> "bytes"
    TCap Nothing -> "cap"
    TCap (Just target) -> "cap<" ++ target ++ ">"
    TNamed name -> case declKind (schemaDecl schema name) of
        KStruct fields ->
            "{" ++ intercalate "," (map (typeToken schema . fieldType) fields) ++ "}"
        KEnum variants ->
            "enum(u32){" ++ intercalate "," (map show (sort (map snd variants))) ++ "}"
        _ -> error "validated value type"

schemaDescriptor :: Schema -> String -> String
schemaDescriptor schema name = case declKind (schemaDecl schema name) of
    KInterface methods ->
        "interface "
            ++ name
            ++ " {\n"
            ++ concatMap fmtMethod methods
            ++ "}"
    _ -> error ("expected interface " ++ name)
  where
    fmtMethod m =
        "  "
            ++ show (methodOrdinal m)
            ++ ": "
            ++ methodName m
            ++ "("
            ++ intercalate ", " (map (typeToken schema . fieldType) (methodParams m))
            ++ ") -> "
            ++ typeToken schema (methodRet m)
            ++ ";\n"

schemaHash :: Schema -> String -> Integer
schemaHash schema name = schemaHash128 (BS8.pack (schemaDescriptor schema name))
