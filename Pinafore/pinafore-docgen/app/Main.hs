module Main
    ( main
    )
where

import Pinafore.Documentation
import Pinafore.Options
import Pinafore.Version
import Shapes

import Options
import Pinafore.DocGen

main :: IO ()
main =
    getOptions >>= \case
        ShowVersionOption -> printVersion
        ModuleDocOption ropts json modname -> do
            libraryContext <- getLibraryContext ropts
            let generate = if json then generateJSONDoc else generateCommonMarkDoc
            generate stdout libraryContext $ MkModuleName modname
