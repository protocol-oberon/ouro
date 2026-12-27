-- The command line's known gaps, numbered as the spec's Known gaps cites them. An open gap is
-- pinned as it behaves today. A fixed gap keeps a test of the right behaviour, "gap N (fixed)",
-- beside its old pin, "gap N (was)", run negated (fixedGap).
module Ouro.Cli.GapsTest
( openGaps
, fixedGaps
) where

import qualified Data.ByteString      as BS
import qualified Data.Text            as T
import           CLI.Project          (Package (..), Project (..), buildProject, defaultPackage, discoverModules)
import           Hedgehog
import           Ouro.Cli.CommandTest (Run (..), ouro, plain, readText, writeFolder)
import           Ouro.Cli.ProjectTest (filesTo, projectBuildsTo, projectFailsTimes, projectFailsWith, writeProject)
import           System.Directory     (doesFileExist)
import           System.Exit          (ExitCode (..))
import           System.FilePath      ((</>))
import           Text.Megaparsec      (initialPos)
import           Utils                (fixedGap)


-- Open gaps, and those kept as they are, each as it behaves today, newest first
openGaps :: Group
openGaps = Group "Known gaps: the command line, open, as they behave today"
    [ ("gap 164: ouro validate reports an error outside the diagnostic form, with no code", withTests 1 . property $ do
                                                        dir <- evalIO (writeFolder "gap-164" [ ("bad.json", "{bad") ])
                                                        run <- evalIO (ouro dir ["validate", "bad.json"])
                                                        exitCode run === ExitFailure 1
                                                        assert ("Compilation Error:" `T.isPrefixOf` err run)
                                                        assert ("expecting \"\"begin_of_the_begin\"\"" `T.isInfixOf` err run)
                                                        assert (not ("Error [" `T.isInfixOf` err run)))
    , ("gap 163: ouro validate reads Linked Art's four time-span keys as dates, and only those", withTests 1 . property $ do
                                                        dir <- evalIO (writeFolder "gap-163" [ ("span.json", "{\"begin_of_the_begin\": \"hello\"}"), ("other.json", "{\"began\": \"hello\"}") ])
                                                        span' <- evalIO (ouro dir ["validate", "span.json"])
                                                        exitCode span' === ExitFailure 1
                                                        assert ("Invalid ISO 8601 Timestamp format for \"begin_of_the_begin\"" `T.isInfixOf` err span')
                                                        other <- evalIO (ouro dir ["validate", "other.json"])
                                                        exitCode other === ExitSuccess)
    , ("gap 27: a renamed graph's old output is left", withTests 1 . property $ do
                                                        dir <- evalIO (writeFolder "build-stale" [ ("main.ouro", "let g : Document =\n  r = 1") ])
                                                        _   <- evalIO (ouro dir ["build"])
                                                        evalIO (BS.writeFile (dir </> "main.ouro") "let h : Document =\n  r = 1")
                                                        run <- evalIO (ouro dir ["build"])
                                                        exitCode run === ExitSuccess
                                                        both <- evalIO (traverse (doesFileExist . (\graph -> dir </> "out" </> "main" </> graph)) ["g.json", "h.json"])
                                                        both === [True, True])
    , ("gap 13 (was): without -o it rewrites its input", fixedGap . withTests 1 . property $ do
                                                        dir <- evalIO (writeFolder "validate-in-place" [ json ])
                                                        run <- evalIO (ouro dir ["validate", "in.json"])
                                                        exitCode run === ExitSuccess
                                                        written <- evalIO (readText (dir </> "in.json"))
                                                        written === formatted)
    ]

-- Fixed gaps, newest first: the behaviour each is now, and the pin of what it was, negated
fixedGaps :: Group
fixedGaps = Group "Known gaps: the command line, fixed, as they behave now and no longer"
    [ ("gap 162 (fixed): ouro validate offers only what it does, indent", withTests 1 . property $ do
                                                        dir <- evalIO (writeFolder "gap-162" [ json, ("more.json", "{\"c\": 3}") ])
                                                        helped <- evalIO (ouro dir ["validate", "--help"])
                                                        assert (not ("merge" `T.isInfixOf` (out helped <> err helped)))
                                                        assert ("indent" `T.isInfixOf` (out helped <> err helped))
                                                        run <- evalIO (ouro dir ["validate", "in.json", "merge", "more.json"])
                                                        exitCode run === ExitFailure 1
                                                        assert (not ("not implemented" `T.isInfixOf` err run)))
    , ("gap 162 (was): ouro validate offers merge, which is not implemented", fixedGap . withTests 1 . property $ do
                                                        dir <- evalIO (writeFolder "gap-162-was" [ json, ("more.json", "{\"c\": 3}") ])
                                                        helped <- evalIO (ouro dir ["validate", "--help"])
                                                        assert ("merge" `T.isInfixOf` out helped)
                                                        run <- evalIO (ouro dir ["validate", "in.json", "merge", "more.json"])
                                                        exitCode run === ExitFailure 1
                                                        assert ("'validate merge' is not implemented yet" `T.isInfixOf` err run))
    , ("gap 161 (fixed): SCP0006 names the bundled folders as an import writes them, linked_art", withTests 1 . property $ do
                                                        dir <- evalIO (writeFolder "gap-161" [ ("main.ouro", "import std/txt\nlet g : Document =\n  r = 1") ])
                                                        run <- evalIO (ouro dir ["build"])
                                                        exitCode run === ExitFailure 1
                                                        assert ("in the folders aat, linked_art, ouro and std" `T.isInfixOf` T.unwords (T.words (plain (err run)))))
    , ("gap 161 (was): SCP0006 names the bundled folder linked_art in the compiler's spelling, linked-art", fixedGap . withTests 1 . property $ do
                                                        dir <- evalIO (writeFolder "gap-161-was" [ ("main.ouro", "import std/txt\nlet g : Document =\n  r = 1") ])
                                                        run <- evalIO (ouro dir ["build"])
                                                        exitCode run === ExitFailure 1
                                                        assert ("in the folders aat, linked-art, ouro and std" `T.isInfixOf` T.unwords (T.words (plain (err run)))))
    , ("gap 149 (fixed): a package setting of the wrong type is named as ML writes it, sources, a text",
          projectFailsWith "gap-149" [ ("package.ouro", "let package : Document = (sources = 1)"), ("main.ouro", "let g : Document =\n  r = 1") ]
                           "TYP0000" ["The package setting sources is a text.", "a text"])
    , ("gap 149 (fixed): and an unknown setting is labelled as it is written, sorces", withTests 1 . property $ do
                                                        dir <- evalIO (writeFolder "gap-149-unknown" [ ("package.ouro", "let package : Document = (sorces = \"src\")"), ("main.ouro", "let g : Document =\n  r = 1") ])
                                                        run <- evalIO (ouro dir ["build"])
                                                        exitCode run === ExitFailure 1
                                                        assert ("Setting: sorces" `T.isInfixOf` plain (err run)))
    , ("gap 149 (was): a package setting of the wrong type is named as the Lisp wrote it, :sources, a String", fixedGap $
          projectFailsWith "gap-149-was" [ ("package.ouro", "let package : Document = (sources = 1)"), ("main.ouro", "let g : Document =\n  r = 1") ]
                           "TYP0000" ["The package setting :sources is a String", "string"])
    , ("gap 149 (was): and an unknown setting is labelled with the Lisp's colon, :sorces", fixedGap . withTests 1 . property $ do
                                                        dir <- evalIO (writeFolder "gap-149-unknown-was" [ ("package.ouro", "let package : Document = (sorces = \"src\")"), ("main.ouro", "let g : Document =\n  r = 1") ])
                                                        run <- evalIO (ouro dir ["build"])
                                                        exitCode run === ExitFailure 1
                                                        assert ("Setting: :sorces" `T.isInfixOf` plain (err run)))
    , ("gap 170 (fixed): a refinement given the wrong number of arguments is named as a type, counted without its subject", withTests 1 . property $ do
                                                        dir <- evalIO (writeFolder "gap-170" [ ("main.ouro", "refinement Aat-Term (n : Natural) =\n  doc \"A term.\"\n  Size n\nlet catalogue : Document =\n  r = [ 1 ] in Aat-Term") ])
                                                        run <- evalIO (ouro dir ["build"])
                                                        exitCode run === ExitFailure 1
                                                        assert ("Expected: 'Aat-Term' takes 1 argument" `T.isInfixOf` plain (err run))
                                                        assert ("Got:      no arguments" `T.isInfixOf` plain (err run)))
    , ("gap 170 (was): a refinement given the wrong number of arguments is named as a value, and counted with its subject", fixedGap . withTests 1 . property $ do
                                                        dir <- evalIO (writeFolder "gap-170-was" [ ("main.ouro", "refinement Aat-Term (n : Natural) =\n  doc \"A term.\"\n  Size n\nlet catalogue : Document =\n  r = [ 1 ] in Aat-Term") ])
                                                        run <- evalIO (ouro dir ["build"])
                                                        exitCode run === ExitFailure 1
                                                        assert ("Expected: 'aat_term' takes 2 arguments" `T.isInfixOf` plain (err run))
                                                        assert ("Got:      1 argument" `T.isInfixOf` plain (err run)))
    , ("gap 166 (fixed): a detail the printer wraps continues in the frame, under the caret", withTests 1 . property $ do
                                                        dir <- evalIO (writeFolder "gap-166" [ ("main.ouro", "refinement Between (lowest_year_allowed : Number) (highest_year_allowed : Geq lowest_year_allowed) =\n  doc \"A number from one to the other.\"\n  <n in Number : n >= lowest_year_allowed and n <= highest_year_allowed>\nlet catalogue : Document =\n  dated   = 1863 in Between 1900 1850") ])
                                                        run <- evalIO (ouro dir ["build"])
                                                        exitCode run === ExitFailure 1
                                                        let printed = T.lines (plain (err run))
                                                        annotate (T.unpack (plain (err run)))
                                                        assert (any ("  │                     type, Geq 1900." `T.isPrefixOf`) printed)
                                                        assert (not (any ("type, Geq" `T.isPrefixOf`) printed)))
    , ("gap 166 (was): a detail the printer wraps continues outside the diagnostic's frame", fixedGap . withTests 1 . property $ do
                                                        dir <- evalIO (writeFolder "gap-166-was" [ ("main.ouro", "refinement Between (lowest_year_allowed : Number) (highest_year_allowed : Geq lowest_year_allowed) =\n  doc \"A number from one to the other.\"\n  <n in Number : n >= lowest_year_allowed and n <= highest_year_allowed>\nlet catalogue : Document =\n  dated   = 1863 in Between 1900 1850") ])
                                                        run <- evalIO (ouro dir ["build"])
                                                        exitCode run === ExitFailure 1
                                                        assert (any ("type, Geq 1900." `T.isPrefixOf`) (T.lines (plain (err run)))))
    , ("gap 160 (fixed): WRN0003 and SCP0000 explain themselves in ML's terms, a module, an operator, a name", withTests 1 . property $ do
                                                        shadow <- evalIO (writeFolder "gap-160-shadow" [ ("main.ouro", "let max x = x\nlet g : Document =\n  r = max 1") ])
                                                        warned <- evalIO (ouro shadow ["build"])
                                                        let said = T.unwords (T.words (plain (err warned)))
                                                        assert ("replaces it throughout the module: in calls, in case heads and under any operator" `T.isInfixOf` said)
                                                        unbound <- evalIO (writeFolder "gap-160-unbound" [ ("main.ouro", "let g : Document =\n  r = nope") ])
                                                        refused <- evalIO (ouro unbound ["build"])
                                                        assert ("Expected: a name bound here" `T.isInfixOf` plain (err refused)))
    , ("gap 160 (was): WRN0003 and SCP0000 explain themselves in the Lisp's terms, Scheme, = as eq, a symbol", fixedGap . withTests 1 . property $ do
                                                        shadow <- evalIO (writeFolder "gap-160-shadow-was" [ ("main.ouro", "let max x = x\nlet g : Document =\n  r = max 1") ])
                                                        warned <- evalIO (ouro shadow ["build"])
                                                        let said = T.unwords (T.words (plain (err warned)))
                                                        assert ("as a definition does in Scheme" `T.isInfixOf` said)
                                                        assert ("(= is eq, ∪ is union)" `T.isInfixOf` said)
                                                        unbound <- evalIO (writeFolder "gap-160-unbound-was" [ ("main.ouro", "let g : Document =\n  r = nope") ])
                                                        refused <- evalIO (ouro unbound ["build"])
                                                        assert ("Expected: a defined symbol" `T.isInfixOf` plain (err refused)))
    , ("gap 159 (fixed): WRN0004 asks a value for snake_case, bad_name", withTests 1 . property $ do
                                                        dir <- evalIO (writeFolder "gap-159" [ ("main.ouro", "let badName = 1\nlet g : Document =\n  r = badName") ])
                                                        run <- evalIO (ouro dir ["build"])
                                                        exitCode run === ExitSuccess
                                                        let said = T.unwords (T.words (plain (err run)))
                                                        assert ("is not named in snake_case" `T.isInfixOf` said)
                                                        assert ("Perhaps rename it 'bad_name'" `T.isInfixOf` said))
    , ("gap 159 (was): WRN0004 asks ML for kebab-case, bad-name, which reads as subtraction", fixedGap . withTests 1 . property $ do
                                                        dir <- evalIO (writeFolder "gap-159-was" [ ("main.ouro", "let badName = 1\nlet g : Document =\n  r = badName") ])
                                                        run <- evalIO (ouro dir ["build"])
                                                        exitCode run === ExitSuccess
                                                        let said = T.unwords (T.words (plain (err run)))
                                                        assert ("is not named in kebab-case" `T.isInfixOf` said)
                                                        assert ("Perhaps rename it 'bad-name'" `T.isInfixOf` said))
    , ("gap 158 (fixed): a parse error's expecting line is printed in the frame, under the caret", withTests 1 . property $ do
                                                        dir <- evalIO (writeFolder "gap-158" [ ("main.ouro", "let Dated = 1\nlet g : Document =\n  r = 1") ])
                                                        run <- evalIO (ouro dir ["build"])
                                                        exitCode run === ExitFailure 1
                                                        assert (any ("  │     expecting" `T.isPrefixOf`) (T.lines (plain (err run)))))
    , ("gap 158 (was): a parse error's expecting line is printed outside the diagnostic's frame", fixedGap . withTests 1 . property $ do
                                                        dir <- evalIO (writeFolder "gap-158-was" [ ("main.ouro", "let Dated = 1\nlet g : Document =\n  r = 1") ])
                                                        run <- evalIO (ouro dir ["build"])
                                                        exitCode run === ExitFailure 1
                                                        assert (any ("expecting" `T.isPrefixOf`) (T.lines (plain (err run)))))
    , ("gap 157 (fixed): WRN0010 and WRN0020 name the type Value as ML writes it", withTests 1 . property $ do
                                                        dir <- evalIO (writeFolder "gap-157" [ ("main.ouro", "let f (x : a) : Number = 1\nrefinement Any =\n  doc \"Anything.\"\n  Value\nlet g : Document =\n  r = f 2") ])
                                                        run <- evalIO (ouro dir ["build"])
                                                        exitCode run === ExitSuccess
                                                        let said = T.unwords (T.words (plain (err run)))
                                                        assert ("Perhaps write Value, or the type meant" `T.isInfixOf` said)
                                                        assert ("is declared over Value, which says nothing" `T.isInfixOf` said))
    , ("gap 157 (was): WRN0010 and WRN0020 name the type Value as the Lisp wrote it, value", fixedGap . withTests 1 . property $ do
                                                        dir <- evalIO (writeFolder "gap-157-was" [ ("main.ouro", "let f (x : a) : Number = 1\nrefinement Any =\n  doc \"Anything.\"\n  Value\nlet g : Document =\n  r = f 2") ])
                                                        run <- evalIO (ouro dir ["build"])
                                                        exitCode run === ExitSuccess
                                                        let said = T.unwords (T.words (plain (err run)))
                                                        assert ("Perhaps write value, or the type meant" `T.isInfixOf` said)
                                                        assert ("is declared over value, which says nothing" `T.isInfixOf` said))
    , ("gap 147 (fixed): a missing source folder names the setting as ML writes it, sources", withTests 1 . property $ do
                                                        dir <- evalIO (writeFolder "gap-147" [ ("package.ouro", "let package : Document = (sources = \"scr\")"), ("src/main.ouro", "let g : Document =\n  r = 1") ])
                                                        run <- evalIO (ouro dir ["build"])
                                                        exitCode run === ExitFailure 1
                                                        assert ("package.ouro's sources is a folder" `T.isInfixOf` T.unwords (T.words (plain (err run)))))
    , ("gap 112 (fixed): a module whose file name has a hyphen is targeted as ML's _", withTests 1 . property $ do
                                                        dir <- evalIO (writeFolder "gap-112" [ ("test-ml.ouro", "let g : Document =\n  r = 1") ])
                                                        run <- evalIO (ouro dir ["build", "-t", "test_ml/g"])
                                                        exitCode run === ExitSuccess
                                                        written <- evalIO (doesFileExist (dir </> "out" </> "test_ml" </> "g.json"))
                                                        written === True)
    , ("gap 112 (was): a module whose file name has a hyphen cannot be targeted", fixedGap . withTests 1 . property $ do
                                                        dir <- evalIO (writeFolder "build-hyphen-module" [ ("test-ml.ouro", "let g : Document =\n  r = 1") ])
                                                        run <- evalIO (ouro dir ["build", "-t", "test_ml/g"])
                                                        exitCode run === ExitFailure 1
                                                        assert ("Perhaps you meant 'test_ml'" `T.isInfixOf` plain (err run)))
    , ("gap 58 (fixed): a diagnostic in no file names where it is, without a line", withTests 1 . property $ do
                                                        dir <- evalIO (writeFolder "gap-58" [ ("a.ouro", "let x : Document =\n  r = 1") ])
                                                        run <- evalIO (ouro dir ["build", "-t", "ouro-mode"])
                                                        exitCode run === ExitFailure 1
                                                        assert ("│-t ouro-mode│" `T.isInfixOf` plain (err run))
                                                        assert (not ("-t ouro-mode:1:1" `T.isInfixOf` plain (err run))))
    , ("gap 40 (fixed): one import cycle is reported once", projectFailsTimes "gap-40-cycle-once" 1 [ ("main.ouro", "import a\nlet g : Document =\n  r = a/f"), ("a.ouro", "import b\nexport f\nlet f = 1"), ("b.ouro", "import a\nexport f\nlet f = 2") ])
    , ("gap 40 (fixed): and an unreadable module once", projectFailsTimes "gap-40-unreadable-once" 1 [ ("main.ouro", "import latin\nlet g : Document =\n  r = latin/f"), ("latin.ouro", "export f\nlet f = \"café\"") ])
    , ("gap 40 (was): one import cycle is reported three times", fixedGap $ projectFailsTimes "gap-40-cycle" 3 [ ("main.ouro", "import a\nlet g : Document =\n  r = a/f"), ("a.ouro", "import b\nexport f\nlet f = 1"), ("b.ouro", "import a\nexport f\nlet f = 2") ])
    , ("gap 40 (was): an unreadable module is reported twice", fixedGap $ projectFailsTimes "gap-40-unreadable" 2 [ ("main.ouro", "import latin\nlet g : Document =\n  r = latin/f"), ("latin.ouro", "export f\nlet f = \"café\"") ])
    , ("gap 38 (fixed): invalid JSON is reported on stderr, and stdout is empty", withTests 1 . property $ do
                                                        dir <- evalIO (writeFolder "gap-38-invalid" [ ("bad.json", "{\"a\":") ])
                                                        run <- evalIO (ouro dir ["validate", "bad.json"])
                                                        exitCode run === ExitFailure 1
                                                        assert ("Compilation Error:" `T.isInfixOf` plain (err run))
                                                        out run === "")
    , ("gap 38 (fixed): and so is an argument it does not take", withTests 1 . property $ do
                                                        dir <- evalIO (writeFolder "gap-38-merge" [ json ])
                                                        run <- evalIO (ouro dir ["validate", "in.json", "merge", "in.json"])
                                                        exitCode run === ExitFailure 1
                                                        assert ("Invalid argument" `T.isInfixOf` plain (err run))
                                                        out run === "")
    , ("gap 38 (was): invalid JSON is reported on stdout", fixedGap . withTests 1 . property $ do
                                                        dir <- evalIO (writeFolder "validate-invalid" [ ("bad.json", "{\"a\":") ])
                                                        run <- evalIO (ouro dir ["validate", "bad.json"])
                                                        exitCode run === ExitFailure 1
                                                        assert ("Compilation Error:" `T.isInfixOf` plain (out run))
                                                        err run === "")
    , ("gap 37 (fixed): a diagnostic written to a file is plain text", withTests 1 . property $ do
                                                        dir <- evalIO (writeFolder "gap-37" [ ("main.ouro", "let g : Document =\n  r = 1 / 0") ])
                                                        run <- evalIO (ouro dir ["build"])
                                                        exitCode run === ExitFailure 1
                                                        assert ("Error [" `T.isInfixOf` err run)
                                                        assert (not ("\ESC" `T.isInfixOf` err run)))
    , ("gap 37 (was): colours are written when the output is not a terminal", fixedGap . withTests 1 . property $ do
                                                        dir <- evalIO (writeFolder "build-colours" [ ("main.ouro", "let g : Document =\n  r = 1 / 0") ])
                                                        run <- evalIO (ouro dir ["build"])
                                                        assert ("\ESC[" `T.isInfixOf` err run))
    , ("gap 36 (fixed): a folder that does not exist is a message, not built from above", withTests 1 . property $ do
                                                    dir <- evalIO (writeProject "gap-36-fixed" [ ("package.ouro", "let package : Document = empty :: Record"), ("main.ouro", "let g : Document =\n  r = 1") ])
                                                    evalIO (buildProject (dir </> "typo") []) >>= \case
                                                        Left message -> assert ("No folder " `T.isPrefixOf` message)
                                                        Right _      -> failure)
    , ("gap 36 (was): a folder that does not exist builds the project above it", fixedGap . withTests 1 . property $ do
                                                    dir <- evalIO (writeProject "gap-36" [ ("package.ouro", "let package : Document = empty :: Record"), ("main.ouro", "let g : Document =\n  r = 1") ])
                                                    evalIO (buildProject (dir </> "typo") []) >>= \case
                                                        Right _ -> success
                                                        Left _  -> failure)
    , ("gap 35 (fixed): a write that fails leaves nothing written", withTests 1 . property $ do
                                                        dir <- evalIO (writeFolder "gap-35" [ ("a.ouro", "let g : Document =\n  r = 1"), ("b.ouro", "let g : Document =\n  r = 2"), ("out/b", "a file where a folder goes") ])
                                                        run <- evalIO (ouro dir ["build"])
                                                        exitCode run === ExitFailure 1
                                                        assert ("Build Failed: a document could not be written, so none was." `T.isInfixOf` plain (out run))
                                                        written <- evalIO (doesFileExist (dir </> "out" </> "a" </> "g.json"))
                                                        staged  <- evalIO (doesFileExist (dir </> "out" </> "a" </> "g.json.partial"))
                                                        (written, staged) === (False, False))
    , ("gap 35 (was): a build writes until a write fails", fixedGap . withTests 1 . property $ do
                                                        dir <- evalIO (writeFolder "build-partial" [ ("a.ouro", "let g : Document =\n  r = 1"), ("b.ouro", "let g : Document =\n  r = 2"), ("out/b", "a file where a folder goes") ])
                                                        run <- evalIO (ouro dir ["build"])
                                                        exitCode run === ExitFailure 1
                                                        assert ("already exists" `T.isInfixOf` plain (err run))
                                                        assert (not (any (`T.isInfixOf` plain (out run)) ["Build Success", "Build Failed"]))
                                                        written <- evalIO (doesFileExist (dir </> "out" </> "a" </> "g.json"))
                                                        written === True)
    , ("gap 34 (fixed): a document's name is checked as a file name, a device's refused", projectFailsWith "gap-34-device" [("main.ouro", "let con : Document =\n  r = 1")] "BLD0019" ["con", "device"])
    , ("gap 34 (was): a device's name is written as a file", fixedGap $ filesTo [("main", "let con : Document =\n  r = 2")]
                                                                  [("out" </> "main" </> "con.json", "{\"r\":2}")])
    , ("gap 33 (fixed): a nested project is skipped whole", withTests 1 . property $ do
                                                    dir   <- evalIO (writeProject "gap-33-fixed" [ ("main.ouro", "let g : Document =\n  r = 1"), ("sub/package.ouro", "let package : Document = (sources = \"src\")"), ("sub/src/x.ouro", "let g : Document =\n  r = 2") ])
                                                    found <- evalIO (discoverModules (Project dir (defaultPackage dir)))
                                                    map fst found === ["main"])
    , ("gap 33 (was): a nested project's files are modules", fixedGap . withTests 1 . property $ do
                                                    dir   <- evalIO (writeProject "gap-33" [ ("main.ouro", "let g : Document =\n  r = 1"), ("sub/package.ouro", "let package : Document = (sources = \"src\")"), ("sub/src/x.ouro", "let g : Document =\n  r = 2") ])
                                                    found <- evalIO (discoverModules (Project dir (defaultPackage dir)))
                                                    assert (any (`elem` map fst found) ["sub/package", "sub/src/x"]))
    , ("gap 32 (fixed): a source folder through .. skips package.ouro", withTests 1 . property $ do
                                                    dir   <- evalIO (writeProject "gap-32-dotdot-fixed" [ ("package.ouro", "let package : Document = (sources = \"src/..\")"), ("main.ouro", "let g : Document =\n  r = 1"), ("src/keep.txt", "a folder to go through") ])
                                                    found <- evalIO (discoverModules (Project dir (Package "src/.." "out" Nothing Nothing (initialPos "package.ouro"))))
                                                    map fst found === ["main"])
    , ("gap 32 (fixed): and one with a trailing slash is one folder", projectBuildsTo "gap-32-slash-fixed" [ ("package.ouro", "let package : Document = (sources = \"src/\")"), ("src/main.ouro", "let g : Document =\n  r = 1") ]
                                                                  [("out" </> "main" </> "g.json", "{\"r\":1}")])
    , ("gap 32 (was): a root through .. builds the project's file", fixedGap . withTests 1 . property $ do
                                                    dir   <- evalIO (writeProject "gap-32-dotdot" [ ("package.ouro", "let package : Document = (sources = \"src/..\")"), ("main.ouro", "let g : Document =\n  r = 1"), ("src/keep.txt", "a folder to go through") ])
                                                    found <- evalIO (discoverModules (Project dir (Package "src/.." "out" Nothing Nothing (initialPos "package.ouro"))))
                                                    map fst found === ["main", "package"])
    ]


-- A JSON file for ouro validate, and the JSON it writes back, indented by two
json :: (FilePath, BS.ByteString)
json = ("in.json", "{\"a\":1,  \"b\":[1,2]}")

formatted :: T.Text
formatted = "{\n  \"a\": 1,\n  \"b\": [\n    1,\n    2\n  ]\n}\n"
