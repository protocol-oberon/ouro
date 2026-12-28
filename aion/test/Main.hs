module Main where

import           Hedgehog    (Group, checkParallel)
import           System.Exit (exitFailure, exitSuccess)


main :: IO ()
main = do
    results <- mapM checkParallel groups

    -- If all groups passed (True), exit gracefully. Otherwise, fail the CI.
    case and results of
        True  -> exitSuccess
        False -> exitFailure


-- Aion's groups, each added here as it is written
groups :: [Group]
groups = []
