module Test.Name
    ( testNames
    )
where

import Shapes
import Shapes.Test

import Pinafore.Test.Internal

throwPureError :: a -> IO ()
throwPureError x = do
    me <- catchPureError x
    case me of
        Just e -> throwExc e
        Nothing -> return ()

testName ::
    forall (a :: Type).
    (Eq a, Show a, IsString a, ShowText a) =>
    String ->
    Text ->
    TestTree
testName input expected =
    testTree input $ do
        let
            found :: a
            found = fromString @a input
        throwPureError found
        assertEqual "text" expected $ showText found
        assertEqual "name" (fromString @a $ unpack expected) found

testEqual ::
    forall (a :: Type).
    (Eq a, Show a) =>
    a ->
    a ->
    TestTree
testEqual input expected =
    testTree (show expected) $ do
        throwPureError input
        assertEqual "" expected input

fullNamePair :: FullName -> Maybe (Namespace, Name)
fullNamePair name = liftA2 (,) (fnSpace name) (fnName name)

testNames :: TestTree
testNames =
    testTree
        "name"
        [ testTree
            "structure"
            [ testEqual "." RootNamespace
            , testEqual "" RootNamespace
            , testEqual "N" (MkNamespace ["N"])
            , testEqual "N." (MkNamespace ["N"])
            , testEqual (fullNamePair "A") (Just (RootNamespace, "A"))
            , testEqual (fullNamePair "B.") (Just (RootNamespace, "B"))
            , testEqual (fullNamePair "C.N") (Just (MkNamespace ["N"], "C"))
            , testEqual (fullNamePair "D.N.") (Just (MkNamespace ["N"], "D"))
            , testEqual "E" (RootFullName "E")
            , testEqual "F." (RootFullName "F")
            , testEqual "G.N" (MkFullName "G" "N.")
            , testEqual "H.N." (MkFullName "H" "N.")
            , testEqual "%%.N" (MkFullName "%%" "N.")
            , testEqual "%%.N." (MkFullName "%%" "N.")
            , testEqual "..N" (MkFullName "." "N.")
            , testEqual "..N." (MkFullName "." "N.")
            , testEqual "A.N" (MkFullNameRef "A" "N")
            , testEqual "B.N." (MkFullNameRef "B" "N.")
            , testEqual "..N" (MkFullNameRef "." "N")
            , testEqual "..N." (MkFullNameRef "." "N.")
            , testEqual "." (MkFullNameRef "." CurrentNamespaceRef)
            ]
        , testTree
            "text"
            [ testName @FullName "A." "A."
            , testName @FullName "B" "B."
            , testName @FullName "C.N" "C.N."
            , testName @FullName "D.N." "D.N."
            ]
        , testTree "internal names" $ do
            let
                name = InternalName 42
                ref = InternalNameRef 42
            assertEqual "reference" ref $ fullNameRef name
            assertEqual "qualified lookup" name $ namespaceConcatFullName "N" ref
            assertEqual "qualification" ref $ namespaceConcat "N" ref
            assertEqual "relative reference" ref $ relativeFullName ["N"] name
            assertEqual "namespace membership" Nothing $ namespaceWithinFullNameRef RootNamespace name
            assertEqual "diagnostic spelling" "%var-42" $ showText ref
            assertBool "distinct from a source name with the same spelling" $ name /= "%var-42"
        ]
