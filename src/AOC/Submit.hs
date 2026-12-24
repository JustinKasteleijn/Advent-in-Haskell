{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings   #-}

module AOC.Submit (submitAnswer) where

import           Control.Monad              (unless)
import           Data.ByteString.Char8      (pack)
import qualified Data.ByteString.Lazy.Char8 as BL
import           Data.List                  (isInfixOf)
import           Network.HTTP.Client
import           Network.HTTP.Client.TLS
import           Network.HTTP.Types.Header  (hCookie, hUserAgent)
import           Network.HTTP.Types.Method  (methodPost)
import           Network.HTTP.Types.Status  (statusCode)
import           Network.HTTP.Types.URI     (renderSimpleQuery)
import           System.Environment         (lookupEnv)

submitAnswer :: Int -> Int -> Int -> String -> IO ()
submitAnswer year day part answer = do
    session <- lookupEnv "AOC_SESSION"

    token <- maybe
        (fail "Missing AOC_SESSION environment variable")
        pure
        session

    manager <- newManager tlsManagerSettings

    request <- parseRequest $
        "https://adventofcode.com/"
        ++ show year ++ "/day/" ++ show day ++ "/answer"

    let request' = request
            { method = methodPost
            , requestHeaders =
                [ (hCookie, pack ("session=" ++ token))
                , (hUserAgent, "Advent-in-Haskell")
                , ("Content-Type", "application/x-www-form-urlencoded")
                ]
            , requestBody = RequestBodyBS $
                renderSimpleQuery False
                    [ ("level", pack (show part))
                    , ("answer", pack answer)
                    ]
            }

    response <- httpLbs request' manager

    let code = response.responseStatus.statusCode
    unless (code == 200) $
        fail $ "Advent of Code returned HTTP status " ++ show code

    let message = parseResponse (BL.unpack (responseBody response))
    putStrLn message

parseResponse :: String -> String
parseResponse html
    | "That's the right answer!" `isInfixOf` html =
        "Accepted! ⭐"
    | "That's not the right answer." `isInfixOf` html =
        "Incorrect answer."
    | "You gave an answer too recently." `isInfixOf` html =
        "Too recently. Wait before submitting again."
    | "You don't seem to be solving the right level." `isInfixOf` html =
        "Already completed or wrong puzzle level."
    | "form method=\"post\" action=\"1/answer\"" `isInfixOf` html =
        "No submission feedback received. Check your request."
    | otherwise =
        "Unknown response from Advent of Code."
