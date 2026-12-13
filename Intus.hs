{- Intus - extract the hidden text from decoy.png

   Usage: runghc Intus.hs decoy.png

   No packages needed: this uses only the base library that
   ships with GHC. It parses the PNG chunks itself, inflates
   the stored (uncompressed) zlib blocks in IDAT, undoes the
   per-row PNG filters, and reads the least significant bit
   of every colour byte.
-}
import Data.Bits ((.&.))
import Data.Char (chr, ord)
import Data.List (isPrefixOf, zipWith4)
import System.Environment (getArgs)
import System.Exit (die)
import System.IO
  ( IOMode (ReadMode)
  , hGetContents
  , hSetEncoding
  , openBinaryFile
  , stdout
  , utf8
  )

main :: IO ()
main = do
  hSetEncoding stdout utf8
  args <- getArgs
  path <- case args of
    (p : _) -> pure p
    [] -> pure "decoy.png"
  handle <- openBinaryFile path ReadMode
  contents <- hGetContents handle
  let bytes = map ord contents
  if take 8 bytes /= [137, 80, 78, 71, 13, 10, 26, 10]
    then die "Not a PNG file."
    else do
      let pngChunks = chunks (drop 8 bytes)
      ihdr <- maybe (die "No IHDR chunk.") pure (lookup "IHDR" pngChunks)
      idat <- maybe (die "No IDAT chunk.") pure (lookup "IDAT" pngChunks)
      let width = be32 (take 4 ihdr)
          bitDepth = ihdr !! 8
          colourType = ihdr !! 9
      if bitDepth /= 8 || colourType /= 2
        then die "Expected an 8-bit RGB PNG."
        else
          let raw = inflateStored (drop 2 idat)
              pixels = concat (rows width raw)
              hidden = bitsToBytes (map (.&. 1) pixels)
          in putStr (extract (decodeUtf8 hidden))

-- PNG chunks: 4-byte big-endian length, 4-byte type, data, 4-byte CRC.
chunks :: [Int] -> [(String, [Int])]
chunks bytes =
  case splitAt 4 bytes of
    (lengthBytes, rest)
      | length lengthBytes == 4 ->
          let len = be32 lengthBytes
              (typeBytes, rest1) = splitAt 4 rest
              (chunkData, rest2) = splitAt len rest1
          in (map chr typeBytes, chunkData) : chunks (drop 4 rest2)
    _ -> []

be32 :: [Int] -> Int
be32 = foldl (\acc b -> acc * 256 + b) 0

-- Inflate a zlib stream made only of stored blocks.
-- The caller has already dropped the 2-byte zlib header.
-- Each block: 1 header byte, 2-byte little-endian length,
-- 2-byte one's complement of the length, then the raw bytes.
inflateStored :: [Int] -> [Int]
inflateStored [] = []
inflateStored (header : rest)
  | blockType /= 0 = error "IDAT is not stored (uncompressed) data."
  | otherwise =
      case rest of
        (lo : hi : _ : _ : rest') ->
          let len = lo + 256 * hi
              (blockData, rest'') = splitAt len rest'
          in blockData ++ if final then [] else inflateStored rest''
        _ -> []
  where
    final = header .&. 1 == 1
    blockType = (header `div` 2) .&. 3

-- Split the inflated data into rows and undo the PNG filter
-- byte at the start of each row. RGB means 3 bytes per pixel,
-- so the "left" neighbour of a byte is 3 positions back.
rows :: Int -> [Int] -> [[Int]]
rows width = go (repeat 0)
  where
    stride = width * 3
    go _ [] = []
    go previous bytes =
      case splitAt (stride + 1) bytes of
        (filterType : row, rest) ->
          let reconstructed = unfilter filterType previous row
          in reconstructed : go reconstructed rest
        _ -> []

unfilter :: Int -> [Int] -> [Int] -> [Int]
unfilter 0 _ row = row
unfilter 1 _ row = reconstructed
  where
    reconstructed =
      zipWith addByte row (replicate 3 0 ++ reconstructed)
unfilter 2 previous row = zipWith addByte row previous
unfilter 3 previous row = reconstructed
  where
    reconstructed =
      zipWith3
        (\x left up -> (x + (left + up) `div` 2) .&. 255)
        row
        (replicate 3 0 ++ reconstructed)
        previous
unfilter 4 previous row = reconstructed
  where
    reconstructed =
      zipWith4
        (\x left up upLeft -> (x + paeth left up upLeft) .&. 255)
        row
        (replicate 3 0 ++ reconstructed)
        previous
        (replicate 3 0 ++ previous)
unfilter _ _ row = row

addByte :: Int -> Int -> Int
addByte x y = (x + y) .&. 255

paeth :: Int -> Int -> Int -> Int
paeth a b c
  | pa <= pb && pa <= pc = a
  | pb <= pc = b
  | otherwise = c
  where
    p = a + b - c
    pa = abs (p - a)
    pb = abs (p - b)
    pc = abs (p - c)

bitsToBytes :: [Int] -> [Int]
bitsToBytes (a : b : c : d : e : f : g : h : rest) =
  (a * 128 + b * 64 + c * 32 + d * 16 + e * 8 + f * 4 + g * 2 + h)
    : bitsToBytes rest
bitsToBytes _ = []

-- Minimal UTF-8 decoder (enough for the hidden table).
decodeUtf8 :: [Int] -> String
decodeUtf8 [] = []
decodeUtf8 (b : bs)
  | b < 128 = chr b : decodeUtf8 bs
  | b < 224 =
      case bs of
        (c : rest) -> chr ((b - 192) * 64 + (c - 128)) : decodeUtf8 rest
        [] -> []
  | b < 240 =
      case bs of
        (c : d : rest) ->
          chr ((b - 224) * 4096 + (c - 128) * 64 + (d - 128))
            : decodeUtf8 rest
        _ -> []
  | b < 248 =
      case bs of
        (c : d : e : rest) ->
          chr
            ( (b - 240) * 262144
                + (c - 128) * 4096
                + (d - 128) * 64
                + (e - 128)
            )
            : decodeUtf8 rest
        _ -> []
  | otherwise = decodeUtf8 bs

extract :: String -> String
extract text
  | "INTUS1\n" `isPrefixOf` text =
      case breakOn "---END---" (drop 7 text) of
        Just before -> before
        Nothing -> drop 7 text
  | otherwise = "Nothing hidden here.\n"

breakOn :: String -> String -> Maybe String
breakOn pat = go ""
  where
    go _ [] = Nothing
    go acc s@(c : cs)
      | pat `isPrefixOf` s = Just (reverse acc)
      | otherwise = go (c : acc) cs
