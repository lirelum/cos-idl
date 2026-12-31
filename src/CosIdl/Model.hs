-- | Resolved declarations shared by both binding generators.
module CosIdl.Model
    ( Type (..)
    , Field (..)
    , Method (..)
    , Facet (..)
    , Slot (..)
    , Kind (..)
    , Decl (..)
    , Module (..)
    , Schema (..)
    ) where

import Data.Word (Word32, Word64)

data Type
    = TVoid
    | TBool
    | TU32
    | TI32
    | TU64
    | TU128
    | TSchemaHash
    | TBytes
    | TCap (Maybe String)
    | TNamed String
    deriving (Show, Eq, Ord)

data Field = Field
    { fieldName :: String
    , fieldType :: Type
    }
    deriving (Show, Eq)

data Method = Method
    { methodOrdinal :: Word32
    , methodName :: String
    , methodParams :: [Field]
    , methodRet :: Type
    }
    deriving (Show, Eq)

data Facet = Facet
    { facetName :: String
    , facetInterface :: String
    , facetRoles :: Word32
    , facetBadge :: Word64
    , facetGrant :: Bool
    }
    deriving (Show, Eq)

data Slot = Slot
    { slotIndex :: Word32
    , slotName :: String
    , slotInterface :: String
    }
    deriving (Show, Eq)

data Kind
    = KConst Type Integer
    | KOpaque
    | KEnum [(String, Word32)]
    | KStruct [Field]
    | KInterface [Method]
    | KObject [Facet]
    | KProcess [Slot]
    | KPassive String
    deriving (Show, Eq)

data Decl = Decl
    { declName :: String
    , declKind :: Kind
    , declLocation :: String
    }
    deriving (Show, Eq)

data Module = Module
    { modPath :: String
    , modImports :: [(String, String)]
    , modDecls :: [Decl]
    }
    deriving (Show, Eq)

newtype Schema = Schema
    { schemaModules :: [Module]
    }
    deriving (Show, Eq)
