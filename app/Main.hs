module Main (main) where

import Data.ByteString.Char8 (pack)
import Data.Proxy (Proxy (..))
import Network.Wai.Handler.Warp (run)
import Servant (serve)
import System.Environment (lookupEnv)

import LambdaLedger.Api (API, server)
import LambdaLedger.Db (mkPool)

apiProxy :: Proxy API
apiProxy = Proxy

main :: IO ()
main = do
  connStr <- maybe defaultConnStr id <$> lookupEnv "DATABASE_URL"
  pool <- mkPool (pack connStr)
  putStrLn "LambdaLedger listening on port 8080"
  run 8080 (serve apiProxy (server pool))
  where
    defaultConnStr =
      "host=db port=5432 user=lambdaledger password=lambdaledger dbname=lambdaledger"
