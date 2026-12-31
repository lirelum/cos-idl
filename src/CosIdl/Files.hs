-- | Load schema trees and write or check generated files.
module CosIdl.Files
    ( load
    , sync
    ) where

import Control.Exception (IOException, try)
import Control.Monad (filterM)
import CosIdl (parseSchema)
import CosIdl.Model (Schema)
import Data.List (find, intercalate, sort)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Set (Set)
import qualified Data.Set as Set
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import System.Directory
    ( createDirectoryIfMissing
    , doesDirectoryExist
    , doesFileExist
    , listDirectory
    , makeAbsolute
    )
import System.FilePath (takeBaseName, takeDirectory, takeExtension, takeFileName, (</>))

readFileText :: FilePath -> IO (Either String T.Text)
readFileText path = do
    res <- try (TIO.readFile path) :: IO (Either IOException T.Text)
    pure $ case res of
        Left e -> Left (path ++ ": " ++ show e)
        Right txt -> Right txt

entries :: FilePath -> IO (Either String [FilePath])
entries path = do
    res <- try (listDirectory path) :: IO (Either IOException [FilePath])
    pure $ case res of
        Left e -> Left (path ++ ": " ++ show e)
        Right es -> Right (map (path </>) (sort es))

isSchema :: FilePath -> Bool
isSchema path = takeExtension path == ".cos"

-- | @\<layer\>/\<module\>.cos@ names the module @\<layer\>::\<module\>@.
modulePath :: FilePath -> IO (Either String String)
modulePath file = do
    absRes <- try (makeAbsolute file) :: IO (Either IOException FilePath)
    pure $ case absRes of
        Left e -> Left (file ++ ": " ++ show e)
        Right absPath ->
            let layer = takeFileName (takeDirectory absPath)
                name = takeBaseName absPath
             in if null layer || null name
                    then Left (file ++ ": expected <layer>/<module>.cos")
                    else Right (layer ++ "::" ++ name)

collect :: FilePath -> IO (Either String [(String, T.Text)])
collect source = do
    isDir <- doesDirectoryExist source
    if not isDir
        then
            if not (isSchema source)
                then pure (Left (source ++ ": expected a .cos file or a directory of <layer>/<module>.cos files"))
                else do
                    mpRes <- modulePath source
                    case mpRes of
                        Left e -> pure (Left e)
                        Right mp -> do
                            txtRes <- readFileText source
                            pure $ fmap (\t -> [(mp, t)]) txtRes
        else do
            esRes <- entries source
            case esRes of
                Left e -> pure (Left e)
                Right es -> do
                    layers <- filterM doesDirectoryExist es
                    acc <- foldM'
                        ( \out layerDir -> do
                            subRes <- entries layerDir
                            case subRes of
                                Left e -> pure (Left e)
                                Right subEs -> do
                                    let schemas = filter isSchema subEs
                                    foldM'
                                        ( \o f -> do
                                            mpRes <- modulePath f
                                            case mpRes of
                                                Left e -> pure (Left e)
                                                Right mp -> do
                                                    txtRes <- readFileText f
                                                    pure $ fmap (\t -> o ++ [(mp, t)]) txtRes
                                        )
                                        (Right out)
                                        schemas
                        )
                        (Right [])
                        layers
                    pure $ case acc of
                        Left e -> Left e
                        Right [] -> Left (source ++ ": no <layer>/<module>.cos files")
                        Right xs -> Right xs

foldM' :: Monad m => (b -> a -> m (Either String b)) -> Either String b -> [a] -> m (Either String b)
foldM' _ (Left e) _ = pure (Left e)
foldM' _ (Right b) [] = pure (Right b)
foldM' f (Right b) (x : xs) = do
    res <- f b x
    foldM' f res xs

-- | Parse and validate @sources@ together with the @includes@ they import from.
load :: [FilePath] -> [FilePath] -> IO (Either String (Schema, Set String))
load sources includes = do
    srcRes <- foldM'
        ( \acc src -> do
            r <- collect src
            pure (fmap (acc ++) r)
        )
        (Right [])
        sources
    case srcRes of
        Left e -> pure (Left e)
        Right mods -> do
            let selected = Set.fromList (map fst mods)
            allRes <- foldM'
                ( \acc inc -> do
                    r <- collect inc
                    pure $ case r of
                        Left e -> Left e
                        Right found -> foldM'' mergeInclude (Right acc) found
                )
                (Right mods)
                includes
            pure $ case allRes of
                Left e -> Left e
                Right allMods -> do
                    schema <- parseSchema allMods
                    Right (schema, selected)
  where
    mergeInclude acc (p, txt) = case find (\(ep, _) -> ep == p) acc of
        Just (_, existing)
            | existing == txt -> Right acc
            | otherwise -> Left ("conflicting definitions of module " ++ p)
        Nothing -> Right (acc ++ [(p, txt)])

    foldM'' _ (Left e) _ = Left e
    foldM'' _ (Right b) [] = Right b
    foldM'' f (Right b) (x : xs) = foldM'' f (f b x) xs

-- | Write @files@, or with @check@ report any that are missing or differ.
sync :: Map FilePath String -> [FilePath] -> Bool -> IO (Either String ())
sync files ownedDirs check = do
    drift1 <- goWrite (Map.toList files) []
    drift2 <- goCheckObsolete ownedDirs []
    let drift = drift1 ++ drift2
    if null drift
        then pure (Right ())
        else pure (Left (intercalate "\n" drift))
  where
    goWrite [] acc = pure (reverse acc)
    goWrite ((dest, src) : rest) acc = do
        exists <- doesFileExist dest
        same <-
            if exists
                then do
                    oldRes <- readFileText dest
                    pure $ case oldRes of
                        Right old -> T.unpack old == src
                        Left _ -> False
                else pure False
        if same
            then goWrite rest acc
            else
                if check
                    then goWrite rest (("missing or changed: " ++ dest) : acc)
                    else do
                        createDirectoryIfMissing True (takeDirectory dest)
                        wRes <- try (writeFile dest src) :: IO (Either IOException ())
                        case wRes of
                            Left e -> pure [dest ++ ": " ++ show e]
                            Right () -> do
                                putStrLn ("wrote " ++ dest)
                                goWrite rest acc

    goCheckObsolete [] acc = pure (reverse acc)
    goCheckObsolete (dir : dirs) acc = do
        isDir <- doesDirectoryExist dir
        if not isDir
            then goCheckObsolete dirs acc
            else do
                esRes <- entries dir
                case esRes of
                    Left e -> pure [e]
                    Right es -> do
                        filePaths <- filterM doesFileExist es
                        acc' <- foldObs filePaths acc
                        goCheckObsolete dirs acc'

    foldObs [] acc = pure acc
    foldObs (p : ps) acc = do
        if Map.member p files
            then foldObs ps acc
            else do
                txtRes <- readFileText p
                case txtRes of
                    Left e -> pure (e : acc)
                    Right txt ->
                        let firstLine = case T.lines txt of
                                (l : _) -> T.unpack l
                                [] -> ""
                         in if "Generated by cos-idl" `isInfixOf` firstLine
                                then foldObs ps (("obsolete generated file, remove " ++ p) : acc)
                                else foldObs ps acc

    isInfixOf needle haystack = T.pack needle `T.isInfixOf` T.pack haystack
