-- | Validate the entire import graph before handing a schema to either backend.
module CosIdl.Validate
    ( validate
    , snake
    , maxInlinePayload
    , ownerFacetBadge
    ) where

import Control.Monad (forM_, unless, when)
import CosIdl.Model
import Data.Char (isAsciiLower, isAsciiUpper, toLower)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Word (Word64)

ownerFacetBadge :: Word64
ownerFacetBadge = 1

maxInlinePayload :: Int
maxInlinePayload = 896

snake :: String -> String
snake [] = []
snake (c0 : cs) = toLower c0 : go (isAsciiLower c0) (toLower c0) cs
  where
    go _ _ [] = []
    go prevLower prevOut (c : rest)
        | isAsciiUpper c && prevOut /= '_' && prevLower =
            '_' : toLower c : go (isAsciiLower c) (toLower c) rest
        | otherwise =
            let lc = toLower c
             in lc : go (isAsciiLower c) lc rest

unique :: (Ord a, Show a) => String -> [a] -> Either String ()
unique what = go Set.empty
  where
    go _ [] = Right ()
    go seen (x : xs)
        | Set.member x seen = Left ("duplicate " ++ what ++ " '" ++ unquote (show x) ++ "'")
        | otherwise = go (Set.insert x seen) xs
    unquote s = case s of
        ('"' : rest) | not (null rest) && last rest == '"' -> init rest
        _ -> s

uniqueStr :: String -> [String] -> Either String ()
uniqueStr what = go Set.empty
  where
    go _ [] = Right ()
    go seen (x : xs)
        | Set.member x seen = Left ("duplicate " ++ what ++ " '" ++ x ++ "'")
        | otherwise = go (Set.insert x seen) xs

names :: String -> [String] -> Either String ()
names what xs = uniqueStr what (map snake xs)

layerOf :: String -> String
layerOf p = case break (== ':') p of
    (l, ':' : ':' : _) -> l
    _ -> p

replaceColonColon :: String -> String
replaceColonColon [] = []
replaceColonColon (':' : ':' : rest) = '/' : replaceColonColon rest
replaceColonColon (c : rest) = c : replaceColonColon rest

validateImports ::
    Module ->
    Map String Module ->
    Set String ->
    Set String ->
    Either String (Set String)
validateImports m mods stack done
    | Set.member (modPath m) done = Right done
    | Set.member (modPath m) stack = Left ("cyclic import of " ++ modPath m)
    | otherwise = do
        names "import" (map snd (modImports m))
        let stack' = Set.insert (modPath m) stack
            from = layerOf (modPath m)
        done' <- foldM' (\acc (path, name) -> do
            let to = layerOf path
                allowed =
                    from == to
                        || to == "core"
                        || (from == "apps" && to `elem` ["drivers", "formats"])
            unless allowed $
                Left (from ++ " cannot import " ++ path)
            dep <- case Map.lookup path mods of
                Nothing -> Left ("unknown module " ++ path)
                Just d -> Right d
            unless (any (\d -> declName d == name) (modDecls dep)) $
                Left ("unknown import " ++ path ++ "::" ++ name)
            validateImports dep mods stack' acc
            ) done (modImports m)
        Right (Set.insert (modPath m) done')

foldM' :: Monad m => (b -> a -> m b) -> b -> [a] -> m b
foldM' f z = foldl' (\mb a -> mb >>= \b -> f b a) (pure z)

lookupDecl :: Map String Decl -> String -> Decl
lookupDecl declMap name = case Map.lookup name declMap of
    Just d -> d
    Nothing -> error ("resolved declaration: " ++ name)

resolveInModule :: Module -> Map String Decl -> String -> Either String Kind
resolveInModule m declMap name
    | any (\d -> declName d == name) (modDecls m)
        || any (\(_, n) -> n == name) (modImports m) =
        Right (declKind (lookupDecl declMap name))
    | otherwise = Left ("unknown or unimported name '" ++ name ++ "'")

checkInterface :: Module -> Map String Decl -> String -> Either String ()
checkInterface m declMap name = do
    k <- resolveInModule m declMap name
    case k of
        KInterface _ -> Right ()
        _ -> Left ("expected an interface, found '" ++ name ++ "'")

checkType :: Module -> Map String Decl -> Type -> Either String ()
checkType m declMap ty = case ty of
    TCap (Just n) -> do
        k <- resolveInModule m declMap n
        case k of
            KInterface _ -> Right ()
            KOpaque -> Right ()
            _ -> Left ("'" ++ n ++ "' is not a capability type")
    TNamed n -> do
        k <- resolveInModule m declMap n
        case k of
            KStruct _ -> Right ()
            KEnum _ -> Right ()
            _ -> Left ("'" ++ n ++ "' is not a value type")
    _ -> Right ()

validateDecl :: Module -> Map String Decl -> Decl -> Either String ()
validateDecl m declMap decl =
    let nonempty xs =
            when (null xs) $
                Left ("empty declaration '" ++ declName decl ++ "'")
     in case declKind decl of
            KOpaque -> Right ()
            KConst ty val -> case ty of
                TI32
                    | val >= -2147483648 && val <= 2147483647 -> Right ()
                TU32
                    | val >= 0 && val <= 4294967295 -> Right ()
                TU64
                    | val >= 0 && val <= 18446744073709551615 -> Right ()
                _ -> Left "expected an in-range i32, u32 or u64 constant"
            KEnum variants -> do
                nonempty variants
                names "variant" (map fst variants)
                unique "discriminant" (map snd variants)
            KStruct fields -> do
                nonempty fields
                names "field" (map fieldName fields)
                forM_ fields $ \f -> do
                    case fieldType f of
                        TVoid -> Left ("field '" ++ fieldName f ++ "' requires a fixed-size value")
                        TBytes -> Left ("field '" ++ fieldName f ++ "' requires a fixed-size value")
                        TCap _ -> Left ("field '" ++ fieldName f ++ "' requires a fixed-size value")
                        _ -> pure ()
                    checkType m declMap (fieldType f)
            KInterface methods -> do
                nonempty methods
                names "method" (map methodName methods)
                unique "ordinal" (map methodOrdinal methods)
                forM_ methods $ \meth -> do
                    when (methodOrdinal meth == 0) $
                        Left "method ordinals must be positive"
                    names "parameter" (map fieldName (methodParams meth))
                    let capCount = length [() | f <- methodParams meth, TCap _ <- [fieldType f]]
                    when (capCount > 1) $
                        Left (methodName meth ++ " accepts more than one capability")
                    when
                        ( methodRet meth == TBytes
                            && not (any (\p -> fieldName p == "max_len" && fieldType p == TU32) (methodParams meth))
                        )
                        $ Left (methodName meth ++ " requires a max_len: u32 parameter")
                    forM_ (methodParams meth) $ \p -> do
                        when (fieldType p == TVoid) $
                            Left "void is return-only"
                        checkType m declMap (fieldType p)
                    checkType m declMap (methodRet meth)
            KObject facets -> do
                nonempty facets
                names "facet" (map facetName facets)
                uniqueStr "facet interface" (map facetInterface facets)
                forM_ facets $ \f -> do
                    when (facetRoles f == 0) $
                        Left "facet must have at least one role"
                    checkInterface m declMap (facetInterface f)
            KProcess slots -> do
                nonempty slots
                names "slot" (map slotName slots)
                unique "slot index" (map slotIndex slots)
                forM_ slots $ \s ->
                    checkInterface m declMap (slotInterface s)
            KPassive iface ->
                checkInterface m declMap iface

width ::
    Map String Decl ->
    Type ->
    Map String (Maybe Int) ->
    Either String (Int, Map String (Maybe Int))
width declMap ty sizes = case ty of
    TVoid -> Right (0, sizes)
    TCap _ -> Right (0, sizes)
    TBool -> Right (1, sizes)
    TU32 -> Right (4, sizes)
    TI32 -> Right (4, sizes)
    TBytes -> Right (4, sizes)
    TU64 -> Right (8, sizes)
    TU128 -> Right (16, sizes)
    TSchemaHash -> Right (16, sizes)
    TNamed name -> case Map.lookup name sizes of
        Just Nothing -> Left ("recursive struct '" ++ name ++ "'")
        Just (Just sz) -> Right (sz, sizes)
        Nothing -> do
            let sizes0 = Map.insert name Nothing sizes
            (sz, sizes1) <- case declKind (lookupDecl declMap name) of
                KStruct fields -> foldM'
                    ( \(acc, sm) f -> do
                        (fsz, sm') <- width declMap (fieldType f) sm
                        let acc' = acc + fsz
                        when (acc' > maxInlinePayload) $
                            Left (name ++ " exceeds inline payload limit")
                        Right (acc', sm')
                    )
                    (0, sizes0)
                    fields
                _ -> Right (4, sizes0)
            Right (sz, Map.insert name (Just sz) sizes1)

reservedTypeNames :: [String]
reservedTypeNames =
    ["void", "cap", "bytes", "bool", "u32", "i32", "u64", "u128", "SchemaHash"]

validate :: Schema -> Either String Schema
validate (Schema mods) = do
    (modMap, declMap, _, grants) <- foldM'
        ( \(mm, dm, syms, gs) m -> do
            when (Map.member (modPath m) mm) $
                Left ("duplicate module " ++ modPath m)
            let mm' = Map.insert (modPath m) m mm
            (dm', syms', gs') <- foldM'
                ( \(dacc, sacc, gacc) d -> do
                    when (declName d `elem` reservedTypeNames) $
                        Left (declLocation d ++ ": reserved type name " ++ declName d)
                    let key = snake (declName d)
                    case Map.lookup key sacc of
                        Just prev ->
                            Left
                                ( declLocation d
                                    ++ ": duplicate binding '"
                                    ++ declName d
                                    ++ "' (first at "
                                    ++ prev
                                    ++ ")"
                                )
                        Nothing -> pure ()
                    let sacc' = Map.insert key (declLocation d) sacc
                        dacc' = Map.insert (declName d) d dacc
                        gacc' = case declKind d of
                            KInterface meths
                                | any (\meth -> any (\p -> case fieldType p of TCap _ -> True; _ -> False) (methodParams meth)) meths ->
                                    Set.insert (declName d) gacc
                            _ -> gacc
                    Right (dacc', sacc', gacc')
                )
                (dm, syms, gs)
                (modDecls m)
            Right (mm', dm', syms', gs')
        )
        (Map.empty, Map.empty, Map.empty, Set.empty)
        mods

    _ <- foldM'
        ( \done m -> do
            let prefix e = "idl/" ++ replaceColonColon (modPath m) ++ ".cos:1:1: " ++ e
            done' <- case validateImports m modMap Set.empty done of
                Left e -> Left (prefix e)
                Right d -> Right d
            forM_ (modDecls m) $ \d ->
                case validateDecl m declMap d of
                    Left e -> Left (declLocation d ++ ": " ++ declName d ++ ": " ++ e)
                    Right () -> pure ()
            Right done'
        )
        Set.empty
        mods

    _ <- foldM'
        ( \sizes m ->
            foldM'
                ( \szMap d -> case declKind d of
                    KStruct _ -> do
                        (_, szMap') <- case width declMap (TNamed (declName d)) szMap of
                            Left e -> Left (declLocation d ++ ": " ++ e)
                            Right res -> Right res
                        Right szMap'
                    KInterface meths ->
                        foldM'
                            ( \sm meth -> do
                                (req, sm') <- foldM'
                                    ( \(acc, s) p -> do
                                        (psz, s') <- case width declMap (fieldType p) s of
                                            Left e -> Left (declLocation d ++ ": " ++ e)
                                            Right res -> Right res
                                        Right (acc + psz, s')
                                    )
                                    (0, sm)
                                    (methodParams meth)
                                when (req > maxInlinePayload) $
                                    Left (declLocation d ++ ": " ++ methodName meth ++ " exceeds inline payload limit")
                                Right sm'
                            )
                            szMap
                            meths
                    _ -> Right szMap
                )
                sizes
                (modDecls m)
        )
        Map.empty
        mods

    let updateDecl d = case declKind d of
            KObject facets ->
                d { declKind = KObject [f { facetGrant = Set.member (facetInterface f) grants } | f <- facets] }
            _ -> d
        mods' = [m { modDecls = map updateDecl (modDecls m) } | m <- mods]
    Right (Schema mods')
