{-# LANGUAGE OverloadedStrings #-}

module AOC.Client (downloadInput) where

import Control.Monad (unless)
import qualified Data.ByteString.Char8 as BS
import qualified Data.ByteString.Lazy as BL
import Network.HTTP.Client
import Network.HTTP.Client.TLS
import Network.HTTP.Types.Status (statusCode)
import System.Environment (lookupEnv)

downloadInput :: Int -> Int -> IO BS.ByteString
downloadInput year day = do
    session <- lookupEnv "AOC_SESSION"

    token <- maybe
        (fail "Missing AOC_SESSION environment variable")
        pure
        session

    manager <- newManager tlsManagerSettings

    request <- parseRequest $
        "https://adventofcode.com/"
        ++ show year ++ "/day/" ++ show day ++ "/input"

    let authenticatedRequest = request
            { requestHeaders =
                [ ("Cookie", BS.pack ("session=" ++ token))
                , ("User-Agent", "github.com/YOUR_USERNAME/Advent-in-Haskell by YOUR_EMAIL")
                ]
            }

    response <- httpLbs authenticatedRequest manager

    let code = statusCode (responseStatus response)

    unless (code == 200) $
        fail $ "AoC returned HTTP status " ++ show code

    pure $ BL.toStrict (responseBody response)
