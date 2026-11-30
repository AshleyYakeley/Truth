module Main
    ( main
    )
where

import Options.Applicative
import Options.Applicative.Help hiding ((</>))
import Shapes
import Shapes.Test

import Options

parseResult :: Show a => ParserResult a -> Result String a
parseResult (Success a) = SuccessResult a
parseResult r = FailureResult $ show r

testOptions :: [String] -> Result String Options -> TestTree
testOptions args expected =
    testTree (intercalate " " args) $ let
        found = parseResult $ execParserPure defaultPrefs optParserInfo args
        in assertEqual "" expected found

testOptionParsing :: TestTree
testOptionParsing =
    testTree
        "option-parsing"
        [ testOptions ["-v"] $ SuccessResult ShowVersionOption
        , testOptions ["--version"] $ SuccessResult ShowVersionOption
        , testTree
            "script"
            [ testOptions ["scriptname"]
                $ SuccessResult
                $ RunFileOption (MkRunOptions [] Nothing) False ("scriptname", [], [])
            , testOptions ["scriptname", "a"]
                $ SuccessResult
                $ RunFileOption (MkRunOptions [] Nothing) False ("scriptname", ["a"], [])
            , testOptions ["scriptname", "-x"]
                $ SuccessResult
                $ RunFileOption (MkRunOptions [] Nothing) False ("scriptname", ["-x"], [])
            , testOptions ["scriptname", "--opt"]
                $ SuccessResult
                $ RunFileOption (MkRunOptions [] Nothing) False ("scriptname", ["--opt"], [])
            , testOptions ["scriptname", "-n"]
                $ SuccessResult
                $ RunFileOption (MkRunOptions [] Nothing) False ("scriptname", ["-n"], [])
            , testOptions ["scriptname", "-v"]
                $ SuccessResult
                $ RunFileOption (MkRunOptions [] Nothing) False ("scriptname", ["-v"], [])
            , testOptions ["scriptname", "--data", "dpath"]
                $ SuccessResult
                $ RunFileOption (MkRunOptions [] Nothing) False ("scriptname", ["--data", "dpath"], [])
            , testOptions ["-n", "scriptname"]
                $ SuccessResult
                $ RunFileOption (MkRunOptions [] Nothing) True ("scriptname", [], [])
            , testOptions ["--imply", "pqr=vv", "scriptname"]
                $ SuccessResult
                $ RunFileOption (MkRunOptions [] Nothing) False ("scriptname", [], [("pqr", "vv")])
            , testOptions ["--imply", "a=1", "--imply", "b=2", "--imply", "c=3", "scriptname"]
                $ SuccessResult
                $ RunFileOption (MkRunOptions [] Nothing) False ("scriptname", [], [("a", "1"), ("b", "2"), ("c", "3")])
            , testOptions ["-n", "scriptname", "-n"]
                $ SuccessResult
                $ RunFileOption (MkRunOptions [] Nothing) True ("scriptname", ["-n"], [])
            , testOptions ["-I", "incpath", "scriptname"]
                $ SuccessResult
                $ RunFileOption (MkRunOptions ["incpath"] Nothing) False ("scriptname", [], [])
            , testOptions ["-I", "path1", "-I", "path2", "scriptname"]
                $ SuccessResult
                $ RunFileOption (MkRunOptions ["path1", "path2"] Nothing) False ("scriptname", [], [])
            , testOptions ["--include", "incpath", "scriptname"]
                $ SuccessResult
                $ RunFileOption (MkRunOptions ["incpath"] Nothing) False ("scriptname", [], [])
            , testOptions ["--include", "path1", "--include", "path2", "scriptname"]
                $ SuccessResult
                $ RunFileOption (MkRunOptions ["path1", "path2"] Nothing) False ("scriptname", [], [])
            , testOptions ["--data", "dpath", "scriptname"]
                $ SuccessResult
                $ RunFileOption (MkRunOptions [] (Just "dpath")) False ("scriptname", [], [])
            , testOptions ["--data", "dpath", "scriptname", "arg1"]
                $ SuccessResult
                $ RunFileOption (MkRunOptions [] (Just "dpath")) False ("scriptname", ["arg1"], [])
            , testOptions ["--data", "dpath", "scriptname", "arg1", "arg2"]
                $ SuccessResult
                $ RunFileOption (MkRunOptions [] (Just "dpath")) False ("scriptname", ["arg1", "arg2"], [])
            , testOptions ["-n", "--data", "dpath", "scriptname", "arg1", "arg2"]
                $ SuccessResult
                $ RunFileOption (MkRunOptions [] (Just "dpath")) True ("scriptname", ["arg1", "arg2"], [])
            ]
        , testTree
            "run"
            [ testOptions ["--run", "pure ()"]
                $ SuccessResult
                $ RunTextOption (MkRunOptions [] Nothing) False ("pure ()", [], [])
            , testOptions ["--run", "pure ()", "a", "-x", "--data", "dpath", "--run", "other"]
                $ SuccessResult
                $ RunTextOption (MkRunOptions [] Nothing) False ("pure ()", ["a", "-x", "--data", "dpath", "--run", "other"], [])
            , testOptions ["--run", "pure ()", "-n"]
                $ SuccessResult
                $ RunTextOption (MkRunOptions [] Nothing) False ("pure ()", ["-n"], [])
            , testOptions ["-n", "--imply", "a=1", "--imply", "b=x=y", "-I", "incpath", "--data", "dpath", "--run", "pure ()", "arg"]
                $ SuccessResult
                $ RunTextOption (MkRunOptions ["incpath"] (Just "dpath")) True ("pure ()", ["arg"], [("a", "1"), ("b", "x=y")])
            , testOptions ["--no-run", "--run", "pure ()"]
                $ SuccessResult
                $ RunTextOption (MkRunOptions [] Nothing) True ("pure ()", [], [])
            , testOptions ["scriptname", "--run", "pure ()"]
                $ SuccessResult
                $ RunFileOption (MkRunOptions [] Nothing) False ("scriptname", ["--run", "pure ()"], [])
            , testTree "missing script" $ case execParserPure defaultPrefs optParserInfo ["--run"] of
                Failure _ -> return ()
                _ -> assertFailure "accepted --run without a script"
            , testTree "eval unsupported" $ case execParserPure defaultPrefs optParserInfo ["--eval", "1"] of
                Failure _ -> return ()
                _ -> assertFailure "accepted --eval"
            ]
        , testTree
            "interactive"
            [ testOptions ["-i"] $ SuccessResult $ RunInteractiveOption $ MkRunOptions [] Nothing
            , testOptions ["-i", "--data", "dpath"]
                $ SuccessResult
                $ RunInteractiveOption
                $ MkRunOptions []
                $ Just "dpath"
            , testOptions ["--interactive"] $ SuccessResult $ RunInteractiveOption $ MkRunOptions [] Nothing
            , testOptions ["-I", "incpath", "--interactive"]
                $ SuccessResult
                $ RunInteractiveOption
                $ MkRunOptions ["incpath"] Nothing
            , testOptions ["--include", "incpath", "--interactive"]
                $ SuccessResult
                $ RunInteractiveOption
                $ MkRunOptions ["incpath"] Nothing
            , testOptions ["--interactive", "-I", "incpath"]
                $ SuccessResult
                $ RunInteractiveOption
                $ MkRunOptions ["incpath"] Nothing
            , testOptions ["-I", "path1", "-I", "path2", "--interactive"]
                $ SuccessResult
                $ RunInteractiveOption
                $ MkRunOptions ["path1", "path2"] Nothing
            , testOptions ["--include", "path1", "--include", "path2", "--interactive"]
                $ SuccessResult
                $ RunInteractiveOption
                $ MkRunOptions ["path1", "path2"] Nothing
            , testOptions ["--interactive", "-I", "path1", "-I", "path2"]
                $ SuccessResult
                $ RunInteractiveOption
                $ MkRunOptions ["path1", "path2"] Nothing
            , testOptions ["--interactive", "--data", "dpath"]
                $ SuccessResult
                $ RunInteractiveOption
                $ MkRunOptions []
                $ Just "dpath"
            ]
        ]

testOptionHelp :: TestTree
testOptionHelp =
    testHandleVsFileInDir ("app/main/test") "option-help" $ \h -> do
        let pr = execParserPure defaultPrefs optParserInfo ["--help"]
        case pr of
            Failure (ParserFailure f) ->
                case f "pinafore" of
                    (ph, _, _) -> hPutStrLn h $ renderHelp 80 ph
            _ -> assertFailure "parser didn't fail"

tests :: TestTree
tests = testTree "app" [testOptionParsing, testOptionHelp]

main :: IO ()
main = testMain tests
