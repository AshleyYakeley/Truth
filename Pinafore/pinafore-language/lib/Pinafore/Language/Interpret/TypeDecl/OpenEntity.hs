module Pinafore.Language.Interpret.TypeDecl.OpenEntity
    ( makeOpenEntityTypeBox
    )
where

import Import
import Pinafore.Language.Interpreter
import Pinafore.Language.Type

makeOpenEntityTypeBox :: FullName -> InstantiationPolicy -> RawMarkdown -> QInterpreter (QFixBox () ())
makeOpenEntityTypeBox name ia md =
    withNewTypeID $ \tidsym -> let
        register :: () -> QScopeBuilder ()
        register _ = do
            let
                doc = MkDefDoc (typeDocItem name True [] Nothing) md
                t = openEntityGroundType $ MkOpenEntityType name tidsym ia
            registerGroundType name doc t
            registerSubtypeConversion $ MkSubtypeConversionEntry Verify t entityGroundType coerceSubtypeConversion
        in return $ mkRegisterFixBox register
