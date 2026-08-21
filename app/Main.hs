module Main (main) where

import System.Environment (getArgs)
import Data.List (isPrefixOf)
import Data.Text (pack, unpack, strip)
import Data.Char (chr, isHexDigit, toLower)
import Text.Read (readMaybe)
import Control.Monad (mapM_)
import Data.Char as C
import System.IO (isEOF, withFile, hGetContents, IOMode(ReadMode))

readInputLoop :: IO ()
readInputLoop = do
    eof <- isEOF
    if eof
    then putStr "\n"
    else do
        line <- getLine
        mapM_ convertAndPrint (words line)
        readInputLoop

readFromFile :: String -> IO()
readFromFile fileName = 
    withFile fileName ReadMode $ \handle -> do
        contents <- hGetContents handle
        mapM_ convertAndPrint (streamStrings (lines contents))

convertAndPrint :: String -> IO()
convertAndPrint input = do
    let character = case input of
            ('0':'b':digits) -> chrParsed readBin digits
            (prefix:digits)
              | toLower prefix == 'b' -> chrParsed readBin digits
              | toLower prefix == 'o' -> chrParsed readOct digits
              | toLower prefix == 'x' -> chrParsed readHex digits
            ('0':prefix:digits)
              | toLower prefix == 'x' -> chrParsed readHex digits
            ('0':digits) -> chrParsed readOct digits
            ('0':prefix:digits)
              | toLower prefix == 'o' -> chrParsed readOct digits
            (prefix:'+':number)
              | toLower prefix == 'u' -> chrParsed readDec number
            (prefix:'+':'0':prefix2:number)
              | toLower prefix == 'u' && toLower prefix2 == 'x' -> chrParsed readHex number
            (prefix:'+':prefix2:number)
              | toLower prefix == 'u' && toLower prefix2 == 'x' -> chrParsed readHex number
            (prefix:prefix2:number)
              | toLower prefix == 'u' && toLower prefix2 == 'x' -> chrParsed readHex number
            digits -> chrParsed readDec digits
          where
            chrParsed ::  (String -> Maybe(Int))
                          -> String
                          -> Maybe(Char)
            chrParsed parser str = 
                case parser str of 
                    Nothing -> Nothing
                    Just n -> codePointToChar n

            codePointToChar :: Int -> Maybe Char
            codePointToChar n
                | n < 0 || n > 0x10FFFF = Nothing
                | n >= 0xD800 && n <= 0xDFFF = Nothing
                | otherwise = Just (C.chr n)

            readBin :: String -> Maybe(Int)
            readBin digits
              | null digits = Nothing
              | all (`elem` "01") digits = 
                Just (foldl (\acc d -> acc*2 + fromEnum d - fromEnum '0') 0 digits)
              | otherwise = Nothing

            readOct :: String -> Maybe(Int)
            readOct digits
              | null digits = Nothing
              | all (`elem` "01234567") digits = 
                Just (foldl (\acc d -> acc*8 + fromEnum d - fromEnum '0') 0 digits)
              | otherwise = Nothing

            readDec :: String -> Maybe(Int)
            readDec digits
              | null digits = Nothing
              | all (`elem` "0123456789") digits = 
                Just (foldl (\acc d -> acc*10 + fromEnum d - fromEnum '0') 0 digits)
              | otherwise = Nothing

            readHex :: String -> Maybe(Int)
            readHex digits
              | null digits = Nothing
              | all (`elem` "0123456789abcdef") (map toLower digits) = 
                Just (foldl (\acc d -> acc*16 + if d `elem` "abcdef" then (fromEnum d - fromEnum 'a' + 10) else (fromEnum d - fromEnum '0')) 0 digits)
              | otherwise = Nothing
    case character of
        Nothing -> print "?? "
        Just c -> putStr [c, ' ']


streamStrings :: [String] -> [String]
streamStrings list =
    foldl (\output item -> output ++ (words item)) [] list

main :: IO ()
main = do
    argsRaw <- getArgs
    let args = filter (/="") (map (unpack . strip . pack) argsRaw)
    let len = length args
    if len == 0 then
        readInputLoop
    else
        let hasAt = length (filter ("@" `isPrefixOf`) args)
        in do
            if (hasAt /= 0) then 
                if len /= hasAt then error "Cannot specify a file among normal input."
                else mapM_ readFromFile (map (\(x:xs) -> xs) args)
            else mapM_ convertAndPrint (streamStrings args)
            putStr "\n"
            pure ()
           
