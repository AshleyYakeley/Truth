module Pinafore.Language.Library.Entity.Ordering
    ( orderingEntityLibSection
    )
where

import Import
import Pinafore.Language.Convert
import Pinafore.Language.Library.Defs
import Pinafore.Language.Library.Entity.Literal
import Pinafore.Language.Library.LibraryModule
import Pinafore.Language.Library.Showable

orderingEntityLibSection :: LibraryStuff
orderingEntityLibSection =
    headingBDS
        "Ordering"
        ""
        [ typeBDS "Ordering" "" (MkSomeGroundType orderingGroundType)
            $ fmap
                addNameInRootBDS
                [ valPat0BDS "LT" "Less than." LT
                , valPat0BDS "EQ" "Equal to." EQ
                , valPat0BDS "GT" "Greater than." GT
                ]
        , literalSubtypeRelationEntry @Ordering
        , showableSubtypeRelationEntry "Show as \"<\", \"=\", \">\"." $ \case
            LT -> "<" :: Text
            EQ -> "="
            GT -> ">"
        , namespaceBDS "Ordering"
            $ ordEntries @Ordering
            <> monoidEntries @Ordering
            <> [ addNameInRootBDS $ valBDS "eq" "Equal." $ (==) EQ
               , addNameInRootBDS $ valBDS "ne" "Not equal." $ (/=) EQ
               , addNameInRootBDS $ valBDS "lt" "Less than." $ (==) LT
               , addNameInRootBDS $ valBDS "le" "Less than or equal to." $ (/=) GT
               , addNameInRootBDS $ valBDS "gt" "Greater than." $ (==) GT
               , addNameInRootBDS $ valBDS "ge" "Greater than or equal to." $ (/=) LT
               ]
        ]
