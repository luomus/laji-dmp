module Environment (lookupEnvWithDotenv) where

import Configuration.Dotenv (onMissingFile, parseFile)
import System.Environment (lookupEnv)

lookupEnvWithDotenv :: String -> IO (Maybe String)
lookupEnvWithDotenv name = do
  value <- lookupEnv name
  case value of
    Just _ -> pure value
    Nothing -> lookup name <$> onMissingFile (parseFile ".env") (pure [])
