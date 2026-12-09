{-# LANGUAGE OverloadedStrings #-}

-- | A local export boundary. Only our bounded SVG documents reach librsvg:
-- generated invitations and the operator's gift-voucher template, never a
-- visitor's file or URL. qrencode receives the secret invitation URL on stdin
-- and returns an independently parsed matrix.
module Swwstructor.Server.InvitationArtwork
  ( ArtworkRenderer
  , ArtifactFormat (..)
  , PrintSize
  , printSize
  , printWidth
  , printHeight
  , renderPrintPdf
  , brandFontFaces
  , InvitationStyle (..)
  , InvitationEventDetails (..)
  , ArtworkError (..)
  , newArtworkRenderer
  , renderInvitationArtifact
  , QrMatrix
  , parseQrMatrix
  , encodeQr
  , qrUnitPath
  , invitationSvg
  , wrapInvitationName
  ) where

import Control.Concurrent (threadDelay)
import Control.Concurrent.MVar (MVar, newMVar, putMVar, tryTakeMVar)
import Control.Exception (IOException, finally, mask, onException, try)
import qualified Data.ByteString as BS
import Data.ByteString (ByteString)
import Data.Char (GeneralCategory (..), generalCategory, isControl, isDigit, isHexDigit, ord)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Swwstructor.Html (elAttr, esc, renderHtml)
import Swwstructor.Money (Price, formatPrice)
import Swwstructor.Theme (Color (..), Theme (..), sanitizeCssValue)
import System.Directory (createDirectoryIfMissing, getFileSize, removeFile)
import System.Exit (ExitCode (..))
import System.IO (hClose, openBinaryTempFile)
import System.IO.Error (isDoesNotExistError)
import System.Process (readProcessWithExitCode)
import System.Timeout (timeout)
import Numeric (showFFloat)

data ArtifactFormat = ArtifactPng | ArtifactPdf deriving (Eq, Show)

-- The same invitation link can be shared by a co-host or addressed personally.
-- Style changes presentation only; it never changes the offer or QR payload.
data InvitationStyle = SharedInvitation | PersonalInvitation deriving (Eq, Show)

data InvitationEventDetails = InvitationEventDetails
  { ieDateLabel :: Text
  , ieLocation :: Text
  } deriving (Eq, Show)

-- No input names, tokens, command arguments or converter stderr are retained:
-- those may disclose the bearer link. These constructors retain the safe
-- operation, exit status, output contract and cleanup outcome for the owner.
data ArtworkError
  = ArtworkBusy
  | ArtworkInvalidInput Text
  | ArtworkToolUnavailable Text
  | ArtworkTimedOut Text
  | ArtworkToolFailed Text Int
  | ArtworkInvalidOutput Text
  | ArtworkFileFailure Text
  | ArtworkCleanupFailed (Maybe ArtworkError)
  deriving (Eq, Show)

data ArtworkRenderer = ArtworkRenderer !FilePath !(MVar ())

newArtworkRenderer :: FilePath -> IO ArtworkRenderer
newArtworkRenderer dir = ArtworkRenderer dir <$> newMVar ()

-- Opaque: every row has the same valid QR version width, with one Boolean per
-- module. The four-module quiet zone is added by the SVG renderer, not guessed
-- from the encoder's whitespace.
newtype QrMatrix = QrMatrix [[Bool]]

parseQrMatrix :: Text -> Either ArtworkError QrMatrix
parseQrMatrix encoded
  | T.length encoded > 64000 = invalid
  | side < 21 || side > 177 || (side - 21) `mod` 4 /= 0 = invalid
  | any ((/= 2 * side) . T.length) rows = invalid
  | otherwise = QrMatrix <$> traverse (traverse cell . T.chunksOf 2) rows
  where
    rows = T.lines encoded
    side = length rows
    invalid = Left (ArtworkInvalidOutput "QR encoder returned an invalid square matrix")
    cell "##" = Right True
    cell "  " = Right False
    cell _ = Left (ArtworkInvalidOutput "QR encoder returned an unknown module")

-- | A printed page size in millimetres, as an SVG/CSS length ("210mm").
-- Only plain decimal millimetres up to one metre are admitted, so the value
-- reaches the converter's argument list unchanged and unambiguous.
data PrintSize = PrintSize !Text !Text deriving (Eq, Show)

printSize :: Text -> Text -> Maybe PrintSize
printSize width height = PrintSize <$> millimetres width <*> millimetres height
  where
    millimetres value = do
      number <- T.stripSuffix "mm" value
      let (whole, fraction) = T.breakOn "." number
      if not (T.null whole) && T.length whole <= 4 && T.all isDigit whole
        && (T.null fraction || (T.length fraction >= 2 && T.length fraction <= 4 && T.all isDigit (T.drop 1 fraction)))
        && between 1 999 (read (T.unpack whole) :: Int)
        then Just value else Nothing
    between lo hi n = n >= lo && n <= hi

printWidth, printHeight :: PrintSize -> Text
printWidth (PrintSize w _) = w
printHeight (PrintSize _ h) = h

-- | Encode a URL as a QR matrix (level M, no quiet zone). The URL goes to
-- qrencode on stdin, never as an argument.
encodeQr :: Text -> IO (Either ArtworkError QrMatrix)
encodeQr url
  | BS.length (TE.encodeUtf8 url) > 1024 || T.any isControl url = pure (Left (ArtworkInvalidInput "QR content must be at most 1024 bytes without control characters"))
  | otherwise = do
      qr <- runTool "qrencode" ["-t", "ASCII", "-m", "0", "-l", "M", "-o", "-"] (T.unpack url)
      pure (qr >>= parseQrMatrix . T.pack)

-- | The dark modules as one path filling the unit square, a horizontal run of
-- modules per rectangle. Edges are written from the same fractions, so
-- neighbouring rectangles meet exactly; the quiet zone is the caller's.
qrUnitPath :: QrMatrix -> Text
qrUnitPath (QrMatrix rows) = T.concat
  [ "M" <> at c0 <> " " <> at r <> "H" <> at c1 <> "V" <> at (r + 1) <> "H" <> at c0 <> "Z"
  | (r, row) <- zip [0 :: Int ..] rows
  , (c0, c1) <- runs 0 row ]
  where
    side = length rows
    at i = T.pack (showFFloat (Just 5) (fromIntegral i / fromIntegral side :: Double) "")
    runs _ [] = []
    runs i cells@(dark : _)
      | dark = let len = length (takeWhile id cells) in (i, i + len) : runs (i + len) (drop len cells)
      | otherwise = let len = length (takeWhile not cells) in runs (i + len) (drop len cells)

-- | One export may run at a time; public request pressure cannot create an
-- unbounded converter queue. All mutable file/process work lives here, while
-- the presentation below is a pure value interpreter.
renderInvitationArtifact :: ArtworkRenderer -> ArtifactFormat -> InvitationStyle -> Theme -> Text -> Text -> Price -> Maybe InvitationEventDetails -> IO (Either ArtworkError ByteString)
renderInvitationArtifact (ArtworkRenderer dir gate) format style theme name url ticketPrice event =
  case admissible of
    Left err -> pure (Left err)
    Right () -> exclusively gate 0 $ do
      qr <- runTool "qrencode" ["-t", "ASCII", "-m", "0", "-l", "M", "-o", "-"] (T.unpack url)
      case qr >>= parseQrMatrix . T.pack of
        Left err -> pure (Left err)
        Right matrix -> convertSvg dir format dimensions (invitationSvg style theme name ticketPrice event matrix)
  where
    admissible
      | T.null (T.strip name) || T.length name > 100 || T.any isControl name = Left (ArtworkInvalidInput "Inviter name must contain 1 to 100 visible characters")
      | BS.length (TE.encodeUtf8 url) > 1024 || T.any isControl url || not ("https://" `T.isPrefixOf` url || "http://" `T.isPrefixOf` url) = Left (ArtworkInvalidInput "Invitation URL must be a bounded absolute HTTP URL")
      | maybe False (\v -> invalidText 100 (ieDateLabel v) || invalidText 400 (ieLocation v)) event = Left (ArtworkInvalidInput "Event date and location must contain 1 to 100 and 1 to 400 visible characters respectively")
      | otherwise = Right ()
    invalidText limit value = T.null (T.strip value) || T.length value > limit || T.any isControl value
    dimensions = case format of
      ArtifactPng -> ["--width", "1575", "--height", "2220"]
      ArtifactPdf -> pdfPage (PrintSize "105mm" "148mm")

-- | One PDF page of exactly the given size from a trusted SVG document. A
-- visitor waits up to ten seconds for a busy converter rather than being
-- turned away by somebody else's download.
renderPrintPdf :: ArtworkRenderer -> PrintSize -> Text -> IO (Either ArtworkError ByteString)
renderPrintPdf (ArtworkRenderer dir gate) size svg = exclusively gate 40 (convertSvg dir ArtifactPdf (pdfPage size) svg)

pdfPage :: PrintSize -> [String]
pdfPage (PrintSize w h) = map T.unpack ["--width", w, "--height", h, "--page-width", w, "--page-height", h]

-- | Hold the single export slot for one action. Admission retries every
-- quarter second, at most the given number of times; masking ensures a slot
-- once taken is always returned, even when the request is cancelled.
exclusively :: MVar () -> Int -> IO (Either ArtworkError a) -> IO (Either ArtworkError a)
exclusively gate retries action = mask $ \restore -> do
  admitted <- acquire retries
  case admitted of
    Nothing -> pure (Left ArtworkBusy)
    Just () -> restore action `finally` putMVar gate ()
  where
    acquire left = do
      taken <- tryTakeMVar gate
      case taken of
        Nothing | left > 0 -> threadDelay 250000 >> acquire (left - 1 :: Int)
        _ -> pure taken

-- | The converter writes into a private temporary file, which is read back,
-- checked against the requested format and always removed.
convertSvg :: FilePath -> ArtifactFormat -> [String] -> Text -> IO (Either ArtworkError ByteString)
convertSvg dir format dimensions svg = do
  created <- try (createDirectoryIfMissing True dir >> openBinaryTempFile dir ".artwork-export")
  case created of
    Left (_ :: IOException) -> pure (Left (ArtworkFileFailure "Could not allocate a private export file"))
    Right (path, handle) -> do
      let abandon = do
            _ <- try (hClose handle) :: IO (Either IOException ())
            _ <- try (removeFile path) :: IO (Either IOException ())
            pure ()
      result <- (hClose handle >> renderTo path) `onException` abandon
      cleaned <- try (removeFile path)
      pure $ case cleaned of
        Left (_ :: IOException) -> Left (ArtworkCleanupFailed (either Just (const Nothing) result))
        Right () -> result
  where
    renderTo path = do
      converted <- runTool "rsvg-convert" (["--format", extension, "--output", path] <> dimensions) (T.unpack svg)
      case converted of
        Left err -> pure (Left err)
        Right _ -> do
          loaded <- try $ do
            size <- getFileSize path
            if size <= 0 || size > 16 * 1024 * 1024
              then pure (Left (ArtworkInvalidOutput "Export exceeded its 16 MiB output limit or was empty"))
              else do
                bytes <- BS.readFile path
                pure $ if signature `BS.isPrefixOf` bytes
                  then Right bytes
                  else Left (ArtworkInvalidOutput "Converter output did not match the requested file format")
          pure $ either (\(_ :: IOException) -> Left (ArtworkFileFailure "Could not read the completed export")) id loaded
    extension = case format of ArtifactPng -> "png"; ArtifactPdf -> "pdf"
    signature = case format of
      ArtifactPng -> BS.pack [137,80,78,71,13,10,26,10]
      ArtifactPdf -> "%PDF-"

-- | The print fonts, served same-origin, for pages that preview printed
-- artwork in the browser.
brandFontFaces :: Text
brandFontFaces = T.unlines
  [ "@font-face{font-family:'Cormorant Garamond';src:url('/fonts/okashi-cormorant-garamond-v1.ttf') format('truetype');font-weight:300 700;font-style:normal;font-display:swap}"
  , "@font-face{font-family:Inter;src:url('/fonts/okashi-inter-v1.ttf') format('truetype');font-weight:100 900;font-style:normal;font-display:swap}"
  , "@font-face{font-family:'Noto Serif JP';src:url('/fonts/okashi-noto-serif-jp-v1.ttf') format('truetype');font-weight:200 900;font-style:normal;font-display:swap}"
  ]

-- The packaged tools have bounded output for our bounded inputs. readProcess
-- owns/terminates its child on an async timeout; no shell interprets arguments.
runTool :: Text -> [String] -> String -> IO (Either ArtworkError String)
runTool tool args input = do
  attempted <- try (timeout (15 * 1000000) (readProcessWithExitCode (T.unpack tool) args input))
  pure $ case attempted of
    Left (err :: IOException)
      | isDoesNotExistError err -> Left (ArtworkToolUnavailable tool)
      | otherwise -> Left (ArtworkFileFailure ("Could not run " <> tool <> "; input and native diagnostics withheld because they may contain a private invitation"))
    Right Nothing -> Left (ArtworkTimedOut tool)
    Right (Just (ExitFailure code, _, _)) -> Left (ArtworkToolFailed tool code)
    Right (Just (ExitSuccess, out, _))
      | length out > 64000 -> Left (ArtworkInvalidOutput (tool <> " exceeded its output contract"))
      | otherwise -> Right out

-- | Conservative character-cell wrapping, retaining combining marks with their
-- base. CJK/wide codepoints count as two cells. A single unbroken name wraps
-- too; owner text is never cropped or interpreted as markup.
wrapInvitationName :: Int -> Text -> [Text]
wrapInvitationName cells input = finish (foldl addWord ([], "", 0) pieces)
  where
    pieces = concatMap (finish . foldl step ([], "", 0) . clusters . T.unpack) (T.words input)
    addWord (done, line, used) word
      | T.null line = (done, word, units word)
      | used + 1 + units word > cells = (done <> [line], word, units word)
      | otherwise = (done, line <> " " <> word, used + 1 + units word)
    step (done, line, used) cluster
      | used > 0 && used + width cluster > cells = (done <> [line], cluster, width cluster)
      | otherwise = (done, line <> cluster, used + width cluster)
    finish (done, line, _) = filter (not . T.null) (done <> [T.strip line])
    clusters [] = []
    clusters (c:cs) = let (marks, rest) = span combining cs in T.pack (c:marks) : clusters rest
    combining c = generalCategory c `elem` [NonSpacingMark, SpacingCombiningMark, EnclosingMark] || ord c == 0xfe0f
    units = sum . map width . clusters . T.unpack
    width t = case T.uncons t of
      Nothing -> 0
      Just (c, _) | ord c >= 0x2e80 -> 2
      Just _ -> 1

invitationSvg :: InvitationStyle -> Theme -> Text -> Price -> Maybe InvitationEventDetails -> QrMatrix -> Text
invitationSvg style theme name ticketPrice event (QrMatrix matrix) =
  "<svg xmlns=\"http://www.w3.org/2000/svg\" width=\"105mm\" height=\"148mm\" viewBox=\"0 0 1050 1480\">"
  <> "<rect width=\"1050\" height=\"1480\" fill=\"" <> background <> "\"/>"
  <> "<path d=\"M72 72 H978 M72 1408 H978\" stroke=\"" <> accent <> "\" stroke-width=\"2\"/>"
  <> T.concat [textAt (headlineTop + fromIntegral i * headlineLineHeight) headlineSize display "600" foreground line | (i,line) <- zip [0 :: Int ..] headlineLines]
  <> qrSvg 520
  <> T.concat [textAt (925 + fromIntegral i * detailLineHeight) detailSize body "400" foreground line | (i,line) <- zip [0 :: Int ..] detailLines]
  <> textAt (925 + 2 * detailLineHeight) (min 20 (detailSize * 0.75)) body "400" foreground "(Nominal price: 80 GBP)"
  <> textAt 1294 20 body "400" accent "Okashi School, Japanese pastry & wagashi in London"
  <> textAt 1332 20 body "400" accent "okashi-school.com"
  <> "</svg>"
  where
    -- SVG paint values must not admit url(...), including local file paints.
    -- The site's canonical palette is hexadecimal; invalid owner values get
    -- the brand's safe literal fallback rather than an external reference.
    cleanColor fallback (Color value) = case T.uncons value of
      Just ('#', digits) | T.length digits `elem` [3,6,8] && T.all isHexDigit digits -> value
      _ -> fallback
    background = cleanColor "#fff5f3" (themeBg theme)
    accent = cleanColor "#791a3e" (themeAccent theme)
    foreground = cleanColor "#2d2926" (themeFg theme)
    -- Three text styles: one headline, one details style, one footer. The
    -- canonical display/body stacks use Cormorant Garamond and Inter, with
    -- Noto Serif JP only as their shared Unicode fallback.
    display = sanitizeCssValue (themeDisplayFont theme)
    body = sanitizeCssValue (themeBodyFont theme)
    headlineLines = case style of
      SharedInvitation -> ["Okashi School"] <> wrapInvitationName 36 ("and " <> name <> " invite you") <> ["to a mochi-making class"]
      PersonalInvitation -> wrapInvitationName 36 ("Dear " <> name <> ",") <> ["you are invited to a", "mochi-making class"]
    -- Long names wrap within the same headline style. The whole block scales
    -- together, retaining the sentence's hierarchy and the QR's fixed space.
    headlineSize = minimum [76, 860 / maximum (1 : map lineUnits headlineLines), 370 / (fromIntegral (max 1 (length headlineLines)) * 1.13)]
    lineUnits = sum . map glyphUnits . T.unpack
    glyphUnits c
      | generalCategory c `elem` [NonSpacingMark, SpacingCombiningMark, EnclosingMark] = 0
      | ord c >= 0x2e80 || c `elem` ("MW@%&—" :: String) = 1
      | c `elem` ("ilIjtfr., '’\x2011-" :: String) = 0.4
      | otherwise = 0.6
    headlineLineHeight = headlineSize * 1.13
    headlineTop = 310 - fromIntegral (length headlineLines - 1) * headlineLineHeight / 2
    detailLines = ["Scan to book your place", "Ticket price: " <> formatPrice ticketPrice <> " per person", ""]
      <> maybe ["Choose your evening"] (\v -> wrapInvitationName 57 (ieDateLabel v) <> wrapInvitationName 57 (ieLocation v)) event
    detailSize = min 29 (310 / (fromIntegral (max 1 (length detailLines - 1)) * 1.4))
    detailLineHeight = detailSize * 1.4
    qrSize = 330
    number :: Double -> Text
    number = T.pack . show
    textAt y size family weight fill content = renderHtml $
      elAttr "text" [("x","525"),("y",number y),("text-anchor","middle"),("font-family",family),("font-size",number size),("font-weight",weight),("fill",fill)] (esc content)
    side = length matrix
    scale = qrSize / fromIntegral (side + 8) :: Double
    qrSvg y = "<g transform=\"translate(" <> number ((1050-qrSize)/2) <> " " <> number y <> ") scale(" <> number scale <> ")\">"
      <> "<rect width=\"" <> T.pack (show (side+8)) <> "\" height=\"" <> T.pack (show (side+8)) <> "\" fill=\"white\"/>"
      <> "<path fill=\"black\" d=\""
      <> T.concat ["M" <> T.pack (show (x+4)) <> " " <> T.pack (show (row+4)) <> "h1v1h-1z" | (row,cells) <- zip [0 :: Int ..] matrix, (x,black) <- zip [0 :: Int ..] cells, black]
      <> "\"/></g>"
