-- | Freestanding C11 bindings. Wire codecs operate on individual fields, so
-- padding and alignment of native C structs never affect the protocol.
module CosIdl.Emit.C
    ( emitC
    ) where

import CosIdl (schemaHash)
import CosIdl.Model
import CosIdl.Validate (snake)
import Data.Bits (shiftR)
import Data.Char (toUpper)
import Data.List (find, nub, sort)
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Word (Word32, Word64)
import Text.Printf (printf)

upper :: String -> String
upper = map toUpper . snake

cReserved :: [String]
cReserved =
    words
        "auto break case char const continue default do double else enum extern \
        \float for goto if inline int long register restrict return short signed sizeof static struct \
        \switch typedef union unsigned void volatile while bool true false NULL"

member :: String -> String
member name
    | "_" `isPrefix` name || "cos_" `isPrefix` name || name `elem` cReserved = "cos_" ++ name
    | otherwise = name
  where
    isPrefix p s = take (length p) s == p

cType :: Type -> String
cType ty = case ty of
    TBool -> "bool"
    TU32 -> "uint32_t"
    TI32 -> "int32_t"
    TU64 -> "uint64_t"
    TU128 -> "cos_u128_t"
    TSchemaHash -> "cos_schema_hash_t"
    TCap _ -> "cos_cap_t"
    TNamed name -> "cos_" ++ snake name ++ "_t"
    TVoid -> error "not a value type: void"
    TBytes -> error "not a value type: bytes"

codec :: Type -> String
codec ty = case ty of
    TBool -> "bool"
    TU32 -> "u32"
    TI32 -> "i32"
    TU64 -> "u64"
    TU128 -> "u128"
    TSchemaHash -> "u128"
    TNamed name -> snake name
    _ -> error "not a fixed-size value"

emitEnum :: String -> [(String, Word32)] -> String
emitEnum name variants =
    let n = snake name
        prefix = upper name
     in unlines $
            [ ""
            , "typedef uint32_t cos_" ++ n ++ "_t;"
            ]
                ++ [ "#define COS_" ++ prefix ++ "_" ++ upper v ++ " UINT32_C(" ++ show vid ++ ")"
                   | (v, vid) <- variants
                   ]
                ++ [ "static inline bool cos_" ++ n ++ "_valid(cos_" ++ n ++ "_t v) {"
                   , "    switch (v) {"
                   ]
                ++ [ "    case COS_" ++ prefix ++ "_" ++ upper v ++ ":"
                   | (v, _) <- variants
                   ]
                ++ [ "        return true;"
                   , "    default: return false;"
                   , "    }"
                   , "}"
                   , "static inline cos_ipc_error_t cos_read_" ++ n ++ "(cos_wire_reader_t *r, cos_" ++ n ++ "_t *v) {"
                   , "    COS_TRY(cos_read_u32(r, v));"
                   , "    return cos_" ++ n ++ "_valid(*v) ? COS_OK : COS_INVALID_ARG;"
                   , "}"
                   , "static inline cos_ipc_error_t cos_write_" ++ n ++ "(cos_wire_writer_t *w, cos_" ++ n ++ "_t v) {"
                   , "    return cos_" ++ n ++ "_valid(v) ? cos_write_u32(w, v) : COS_INVALID_ARG;"
                   , "}"
                   ]

emitStruct :: String -> [Field] -> String
emitStruct name fields =
    let n = snake name
     in unlines $
            [ ""
            , "typedef struct {"
            ]
                ++ [ "    " ++ cType (fieldType f) ++ " " ++ member (fieldName f) ++ ";"
                   | f <- fields
                   ]
                ++ [ "} cos_" ++ n ++ "_t;"
                   , "static inline cos_ipc_error_t cos_read_" ++ n ++ "(cos_wire_reader_t *r, cos_" ++ n ++ "_t *v) {"
                   ]
                ++ [ "    COS_TRY(cos_read_" ++ codec (fieldType f) ++ "(r, &v->" ++ member (fieldName f) ++ "));"
                   | f <- fields
                   ]
                ++ [ "    return COS_OK;"
                   , "}"
                   , "static inline cos_ipc_error_t cos_write_" ++ n ++ "(cos_wire_writer_t *w, cos_" ++ n ++ "_t v) {"
                   ]
                ++ [ "    COS_TRY(cos_write_" ++ codec (fieldType f) ++ "(w, v." ++ member (fieldName f) ++ "));"
                   | f <- fields
                   ]
                ++ [ "    return COS_OK;"
                   , "}"
                   ]

emitValue :: Module -> Decl -> (Set String, String) -> (Set String, String)
emitValue m d (done, acc)
    | Set.member (declName d) done = (done, acc)
    | otherwise =
        let done0 = Set.insert (declName d) done
         in case declKind d of
                KEnum variants -> (done0, acc ++ emitEnum (declName d) variants)
                KStruct fields ->
                    let (done1, acc1) = foldl step (done0, acc) fields
                     in (done1, acc1 ++ emitStruct (declName d) fields)
                _ -> (done0, acc)
  where
    step st f = case fieldType f of
        TNamed depName -> case find (\x -> declName x == depName) (modDecls m) of
            Just dep -> emitValue m dep st
            Nothing -> st
        _ -> st

isBound :: Method -> Field -> Bool
isBound m f = methodRet m == TBytes && fieldName f == "max_len"

cSignature :: Method -> String
cSignature m =
    concatMap fmtParam (methodParams m) ++ fmtRet (methodRet m)
  where
    fmtParam f
        | isBound m f = ""
        | fieldType f == TBytes =
            ", const uint8_t *arg_" ++ fieldName f ++ ", uint32_t len_" ++ fieldName f
        | otherwise =
            ", " ++ cType (fieldType f) ++ " arg_" ++ fieldName f
    fmtRet ty = case ty of
        TVoid -> ""
        TBytes -> ", uint8_t *out, uint32_t out_cap, uint32_t *out_len"
        _ -> ", " ++ cType ty ++ " *out"

emitClient :: String -> Method -> String
emitClient name m =
    let prefix = upper name
        meth = methodName m
        methId = upper meth
        nullCheck = case methodRet m of
            TVoid -> []
            TBytes -> ["    if (!out_len || (out_cap && !out)) return COS_INVALID_ARG;"]
            _ -> ["    if (!out) return COS_INVALID_ARG;"]
        writerInit =
            if all (\p -> case fieldType p of TCap _ -> True; _ -> False) (methodParams m)
                then ["    cos_wire_writer_t w = {0};"]
                else
                    [ "    uint8_t req[COS_MAX_INLINE_PAYLOAD];"
                    , "    cos_wire_writer_t w = {req, sizeof req, 0};"
                    ]
        readerInit = ["    uint8_t reply[COS_MAX_INLINE_PAYLOAD];", "    cos_wire_reader_t r;"]
        capArg =
            case find (\f -> case fieldType f of TCap _ -> True; _ -> False) (methodParams m) of
                Just f -> "arg_" ++ fieldName f
                Nothing -> "COS_CAP_NONE"
        writes =
            [ case fieldType f of
                TCap _ -> ""
                TBytes -> "    COS_TRY(cos_write_bytes(&w, arg_" ++ fieldName f ++ ", len_" ++ fieldName f ++ "));"
                _ | isBound m f -> "    COS_TRY(cos_write_u32(&w, cos_bytes_limit(out_cap)));"
                ty -> "    COS_TRY(cos_write_" ++ codec ty ++ "(&w, arg_" ++ fieldName f ++ "));"
            | f <- methodParams m
            ]
        writesClean = filter (not . null) writes
        outCap = case methodRet m of
            TCap _ -> "out"
            _ -> "NULL"
        invokeLines =
            [ "    COS_TRY(cos_invoke(target, COS_" ++ prefix ++ "_SCHEMA, COS_" ++ prefix ++ "_METHOD_" ++ methId ++ ","
            , "                       &w, " ++ capArg ++ ", reply, &r, " ++ outCap ++ "));"
            ]
        retLines = case methodRet m of
            TBytes -> ["    return cos_read_output(&r, out, out_cap, out_len);"]
            TVoid -> ["    return r.remaining ? COS_INVALID_ARG : COS_OK;"]
            TCap _ -> ["    return r.remaining ? COS_INVALID_ARG : COS_OK;"]
            ty ->
                [ "    " ++ cType ty ++ " value;"
                , "    COS_TRY(cos_read_" ++ codec ty ++ "(&r, &value));"
                , "    if (r.remaining) return COS_INVALID_ARG;"
                , "    *out = value;"
                , "    return COS_OK;"
                ]
     in unlines $
            [ ""
            , "static inline cos_ipc_error_t cos_" ++ snake name ++ "_" ++ meth ++ "(cos_cap_t target" ++ cSignature m ++ ") {"
            ]
                ++ nullCheck
                ++ writerInit
                ++ readerInit
                ++ writesClean
                ++ invokeLines
                ++ retLines
                ++ ["}"]

emitCase :: String -> Method -> String
emitCase name m =
    let meth = member (methodName m)
        hasCap = any (\p -> case fieldType p of TCap _ -> True; _ -> False) (methodParams m)
        capCheck = ["        if (call->recv_cap) return COS_INVALID_ARG;" | not hasCap]
        (paramLines, callArgs) = foldl step ([], "call") (methodParams m)
        step (ls, args) f = case fieldType f of
            TCap _ -> (ls, args ++ ", call->recv_cap")
            TBytes ->
                let p = fieldName f
                 in ( ls
                        ++ [ "        const uint8_t *arg_" ++ p ++ ";"
                           , "        uint32_t len_" ++ p ++ ";"
                           , "        COS_TRY(cos_read_bytes(&call->request, &arg_" ++ p ++ ", &len_" ++ p ++ "));"
                           ]
                    , args ++ ", arg_" ++ p ++ ", len_" ++ p
                    )
            ty ->
                let p = fieldName f
                    ls' =
                        ls
                            ++ [ "        " ++ cType ty ++ " arg_" ++ p ++ ";"
                               , "        COS_TRY(cos_read_" ++ codec ty ++ "(&call->request, &arg_" ++ p ++ "));"
                               ]
                    args' = if isBound m f then args else args ++ ", arg_" ++ p
                 in (ls', args')
        checks =
            [ "        if (call->request.remaining) return COS_INVALID_ARG;"
            , "        if (!ops->" ++ meth ++ ") return COS_UNKNOWN_METHOD;"
            ]
        retLines = case methodRet m of
            TBytes ->
                [ "        if (call->reply.capacity < 4) return COS_BUFFER_TOO_SMALL;"
                , "        uint32_t limit = cos_bytes_limit(arg_max_len), len = 0;"
                , "        if (limit > call->reply.capacity - 4) limit = call->reply.capacity - 4;"
                , "        COS_TRY(ops->" ++ meth ++ "(" ++ callArgs ++ ", call->reply.data + 4, limit, &len));"
                , "        if (len > limit) return COS_BUFFER_TOO_SMALL;"
                , "        COS_TRY(cos_write_u32(&call->reply, len));"
                , "        call->reply.len += len;"
                , "        return COS_OK;"
                ]
            TVoid ->
                ["        return ops->" ++ meth ++ "(" ++ callArgs ++ ");"]
            TCap _ ->
                [ "        cos_cap_t cap = COS_CAP_NONE;"
                , "        COS_TRY(ops->" ++ meth ++ "(" ++ callArgs ++ ", &cap));"
                , "        if (!cap) return COS_INVALID_ARG;"
                , "        call->reply_cap = cap;"
                , "        return COS_OK;"
                ]
            ty ->
                [ "        " ++ cType ty ++ " value = {0};"
                , "        COS_TRY(ops->" ++ meth ++ "(" ++ callArgs ++ ", &value));"
                , "        return cos_write_" ++ codec ty ++ "(&call->reply, value);"
                ]
     in unlines $
            ["    case COS_" ++ upper name ++ "_METHOD_" ++ upper (methodName m) ++ ": {"]
                ++ capCheck
                ++ paramLines
                ++ checks
                ++ retLines
                ++ ["    }"]

emitInterface :: String -> [Method] -> Integer -> String
emitInterface name methods h =
    let n = snake name
        prefix = upper name
        lo = fromIntegral h :: Word64
        hi = fromIntegral (h `shiftR` 64) :: Word64
        schemaDefs =
            [ ""
            , printf "#define COS_%s_SCHEMA_LO UINT64_C(0x%016x)" prefix lo
            , printf "#define COS_%s_SCHEMA_HI UINT64_C(0x%016x)" prefix hi
            , "#define COS_" ++ prefix ++ "_SCHEMA ((cos_schema_hash_t){COS_" ++ prefix ++ "_SCHEMA_LO, COS_" ++ prefix ++ "_SCHEMA_HI})"
            ]
        methodDefs =
            [ "#define COS_" ++ prefix ++ "_METHOD_" ++ upper (methodName m) ++ " UINT32_C(" ++ show (methodOrdinal m) ++ ")"
            | m <- methods
            ]
        clients = concatMap (emitClient name) methods
        opsStruct =
            unlines $
                ["", "typedef struct {"]
                    ++ [ "    cos_ipc_error_t (*" ++ member (methodName m) ++ ")(cos_server_call_t *call" ++ cSignature m ++ ");"
                       | m <- methods
                       ]
                    ++ [ "} cos_" ++ n ++ "_ops_t;"
                       , ""
                       , "static inline cos_ipc_error_t cos_" ++ n ++ "_dispatch(const void *table, cos_server_call_t *call) {"
                       , "    const cos_" ++ n ++ "_ops_t *ops = table;"
                       , "    if (!ops) return COS_UNKNOWN_METHOD;"
                       , "    if (call->request.remaining > COS_MAX_INLINE_PAYLOAD) return COS_INVALID_ARG;"
                       , "    switch (call->method) {"
                       ]
        cases = concatMap (emitCase name) methods
        endDispatch = unlines ["    default: return COS_UNKNOWN_METHOD;", "    }", "}"]
     in unlines schemaDefs ++ unlines methodDefs ++ clients ++ opsStruct ++ cases ++ endDispatch

emitObject :: String -> [Facet] -> String
emitObject name facets =
    let sigStart = "\nstatic inline _Noreturn void cos_" ++ snake name ++ "_serve(void *state"
        sigFacets =
            concat
                [ ",\n    const cos_" ++ snake (facetInterface f) ++ "_ops_t *ops_" ++ facetName f
                | f <- facets
                ]
        facetRows =
            [ "        {COS_"
                ++ upper (facetInterface f)
                ++ "_SCHEMA, UINT64_C("
                ++ show (facetBadge f)
                ++ "), UINT32_C("
                ++ show (facetRoles f)
                ++ "), "
                ++ (if facetGrant f then "true" else "false")
                ++ ", ops_"
                ++ facetName f
                ++ ", cos_"
                ++ snake (facetInterface f)
                ++ "_dispatch},"
            | f <- facets
            ]
     in sigStart
            ++ sigFacets
            ++ ") {\n    const cos_facet_t facets[] = {\n"
            ++ unlines facetRows
            ++ "    };\n    cos_object_serve(state, facets, sizeof facets / sizeof facets[0]);\n}\n"

replaceColonColon :: String -> String
replaceColonColon [] = []
replaceColonColon (':' : ':' : rest) = '_' : replaceColonColon rest
replaceColonColon (c : rest) = c : replaceColonColon rest

emitC :: Schema -> Module -> Either String String
emitC schema m = do
    let guard = "COS_GEN_" ++ map toUpper (replaceColonColon (modPath m)) ++ "_H"
        header =
            [ "/* Generated by cos-idl from " ++ modPath m ++ ". Do not edit. */"
            , "#ifndef " ++ guard
            , "#define " ++ guard
            , ""
            , "#include <cos/cos_wire.h>"
            ]
                ++ ["#include <cos/cos_rt.h>" | any (\d -> case declKind d of KObject _ -> True; _ -> False) (modDecls m)]
                ++ [ "#include <cos/gen/" ++ replaceColonColon p ++ ".h>"
                   | p <- sort (nub (map fst (modImports m)))
                   ]
        (_, valuesOut) = foldl (flip (emitValue m)) (Set.empty, "") (modDecls m)
    declsOut <- fmap concat $ mapM (emitDeclMiddle schema) (modDecls m)
    let tailOut = concatMap emitDeclTail (modDecls m)
        endGuard = "\n#endif /* " ++ guard ++ " */\n"
    Right (unlines header ++ valuesOut ++ declsOut ++ tailOut ++ endGuard)
  where
    emitDeclMiddle sch d =
        let name = declName d
            prefix = upper name
         in case declKind d of
                KInterface methods -> Right (emitInterface name methods (schemaHash sch name))
                KConst ty val -> do
                    lit <- case ty of
                        TU32 -> Right ("UINT32_C(" ++ show val ++ ")")
                        TI32 -> Right ("((int32_t)(" ++ show val ++ "))")
                        TU64 -> Right ("UINT64_C(" ++ show val ++ ")")
                        _ -> Left (declLocation d ++ ": unsupported C constant type")
                    Right ("\n#define COS_" ++ prefix ++ " " ++ lit ++ "\n")
                KOpaque -> Right ("\ntypedef cos_cap_t cos_" ++ snake name ++ "_cap_t;\n")
                _ -> Right ""

    emitDeclTail d =
        let prefix = upper (declName d)
         in case declKind d of
                KObject facets -> emitObject (declName d) facets
                KProcess slots ->
                    concat
                        [ "\n#define COS_"
                            ++ prefix
                            ++ "_SLOT_"
                            ++ upper (slotName s)
                            ++ " UINT32_C("
                            ++ show (slotIndex s)
                            ++ ")\n#define COS_"
                            ++ prefix
                            ++ "_SLOT_"
                            ++ upper (slotName s)
                            ++ "_SCHEMA COS_"
                            ++ upper (slotInterface s)
                            ++ "_SCHEMA\n"
                        | s <- slots
                        ]
                KPassive iface ->
                    "\n#define COS_" ++ prefix ++ "_SCHEMA COS_" ++ upper iface ++ "_SCHEMA\n"
                _ -> ""
