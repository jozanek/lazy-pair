-- | A very small test runner.
module Check (Test, check, equal, runTests) where

import Control.Monad (forM, unless)
import System.Exit (exitFailure)

data Test = Test String (Maybe String) -- the name, and the problem if there is one

check :: String -> Bool -> Test
check name ok = Test name (if ok then Nothing else Just "this is not true")

-- | @equal name actual expected@
equal :: (Eq a, Show a) => String -> a -> a -> Test
equal name actual expected
  | actual == expected = Test name Nothing
  | otherwise = Test name (Just ("got " ++ show actual ++ ", expected " ++ show expected))

runTests :: [(String, [Test])] -> IO ()
runTests groups = do
  problems <- forM groups $ \(title, tests) -> do
    putStrLn title
    forM tests $ \(Test name problem) -> do
      putStrLn (maybe "  ok     " (const "  WRONG  ") problem ++ name ++ maybe "" (": " ++) problem)
      pure (maybe 0 (const 1) problem)
  let wrong = sum (map sum problems) :: Int
  putStrLn (show (sum (map length problems)) ++ " checks, " ++ show wrong ++ " wrong")
  unless (wrong == 0) exitFailure
