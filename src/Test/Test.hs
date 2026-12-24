module Test.Test where

assertEqual
  :: (Eq a, Show a)
  => String
  -> a
  -> a
  -> IO ()
assertEqual name expected actual =
  if expected == actual
     then putStrLn $ "✓ " ++ name
     else putStrLn $  "✗ " ++ name
               ++ "\n  Expected: " ++ show expected
               ++ "\n  Got:      " ++ show actual
