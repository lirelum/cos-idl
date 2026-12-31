{-# LANGUAGE OverloadedStrings #-}

module CompilerSpec (spec) where

import Control.Monad (forM_)
import CosIdl (parseSchema, schemaDecl, schemaDescriptor, schemaHash)
import CosIdl.Model (Decl (..), Facet (..), Kind (..))
import Data.List (isInfixOf, isPrefixOf)
import qualified Data.Text as T
import Test.Hspec

spec :: Spec
spec = describe "CosIdl compiler" $ do
    it "structural descriptor is sorted and commits to cap type" $ do
        let input =
                T.unlines
                    [ "opaque Buffer;"
                    , "opaque Other;"
                    , "struct Size { x: u32, y: u32 }"
                    , "enum Format: u32 { Png = 2, Bmp = 1 }"
                    , "interface Image {"
                    , "    2: format_id(data: cap<Buffer>) -> Format;"
                    , "    1: dimensions(data: cap<Buffer>) -> Size;"
                    , "}"
                    ]
            parseOne s = case parseSchema [("formats::image", s)] of
                Left e -> error e
                Right sch -> sch
            schema = parseOne input
        schemaDescriptor schema "Image"
            `shouldBe` "interface Image {\n  1: dimensions(cap<Buffer>) -> {u32,u32};\n  2: format_id(cap<Buffer>) -> enum(u32){1,2};\n}"
        let h = schemaHash schema "Image"
        h `shouldBe` 0xd185830b12aa67d998b87ec44a97fa9b
        schemaHash (parseOne (T.replace "x:" "width:" input)) "Image" `shouldBe` h
        forM_
            [ T.replace "<Buffer>" "<Other>" input
            , T.replace "y: u32" "y: u64" input
            , T.replace "Png = 2" "Png = 3" input
            ]
            $ \changed ->
                schemaHash (parseOne changed) "Image" `shouldNotBe` h

    it "handles explicit imports and facet authority" $ do
        let core = ("core::base", "interface Base { 1: get() -> cap; }")
            app =
                ( "apps::demo"
                , "use core::base::Base; interface Service { 1: send(c: cap<Base>) -> void; } object Demo { facet base: Base[2]; facet control: Service; }"
                )
        case parseSchema [core, app] of
            Left e -> expectationFailure e
            Right schema -> case declKind (schemaDecl schema "Demo") of
                KObject facets -> do
                    map (\f -> (facetBadge f, facetGrant f)) facets `shouldBe` [(2, False), (4, True)]
                other -> expectationFailure ("expected KObject, got " ++ show other)
        parseSchema [core, ("apps::demo", "passive Demo { interface Base; }")]
            `shouldSatisfy` isLeft
        case parseSchema [core, app, ("core::bad", "use apps::demo::Service;")] of
            Left err -> err `shouldSatisfy` ("cannot import" `isInfixOf`)
            Right _ -> expectationFailure "expected layering error"

    it "reports source locations for invalid schemas" $ do
        let cases =
                [ ("interface A { 0: x() -> void; }", "positive")
                , ("interface A { 1: x() -> void; 1: y() -> void; }", "duplicate ordinal")
                , ("interface A { 1: x(a: cap, b: cap) -> void; }", "one capability")
                , ("interface A { 1: x() -> bytes; }", "max_len")
                , ("interface A { 1: x(v: cap<Missing>) -> void; }", "Missing")
                , ("struct A { v: bytes }", "fixed-size")
                , ("struct A { v: B } struct B { v: A }", "recursive")
                , ("object A { facet v: B[0]; }", "role")
                , ("enum A: u32 { One = 1, Two = 1 }", "discriminant")
                , ("struct A { bad u32 }", "expected")
                ]
        forM_ cases $ \(input, reason) -> do
            let src = T.pack ("// comment\n" ++ input)
            case parseSchema [("core::test", src)] of
                Right _ -> expectationFailure ("expected failure for: " ++ input)
                Left msg -> do
                    msg `shouldSatisfy` ("idl/core/test.cos:2:" `isPrefixOf`)
                    msg `shouldSatisfy` (reason `isInfixOf`)

isLeft :: Either a b -> Bool
isLeft (Left _) = True
isLeft (Right _) = False
