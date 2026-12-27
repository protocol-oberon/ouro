module Main where

import           Hedgehog
import qualified Ouro.Cli.CommandTest as Command
import qualified Ouro.Cli.GapsTest    as Gaps
import qualified Ouro.Cli.MessageTest as Message
import qualified Ouro.Cli.ProjectTest as Project
import           System.Exit          (exitFailure, exitSuccess)
import           Utils                (withUtf8Console)


-- The command line's tests: its project code tested from inside, and ouro itself, run as a
-- user runs it. The compiler's own tests are the ouro-test suite.
main :: IO ()
main = withUtf8Console $ do
    messages <- Message.messages
    results  <- mapM checkParallel
        [ -- Projects: package.ouro, the source folder, vendored libraries, and the modules on disk
          Project.packageFiles
        , Project.projectsOnDisk
        , Project.vendoredLibraries
        , Project.chosenGraphs
        , Project.modulesOnDisk
        , Project.sourceFiles
        , Project.projectPreludes
        -- Releases: what each version removes, held by the compiler's version
        , Project.releaseRemovals
        -- The command line: ouro itself, run as a user runs it
        , Command.builds
        , Command.validates
        -- Messages: every code, as ouro prints it, against its golden file
        , messages
        -- Known gaps: an open gap pinned as it is today, a fixed gap as it is now and its old pin negated
        , Gaps.openGaps
        , Gaps.fixedGaps
        ]

    case and results of
        True  -> exitSuccess
        False -> exitFailure
