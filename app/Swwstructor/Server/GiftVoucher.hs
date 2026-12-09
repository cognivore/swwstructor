{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Printable gift vouchers. The operator supplies one SVG template: its root
-- element declares the printed size in millimetres, and its text holds the
-- slots @{{for}}@, @{{from}}@, @{{note}}@ and @{{code}}@. The buyer of a gift
-- ticket fills in the first three; the code comes from the paid ticket. An
-- optional @{{qr}}@ becomes that voucher's own QR code as one path filling
-- the unit square, so the template places it with a transform such as
-- @<g transform="translate(1133 719) scale(203)">{{qr}}</g>@.
-- Nothing the buyer types is stored: it exists only in the request that
-- renders their PDF. Everything here is pure; rendering goes through the
-- shared artwork converter.
module Swwstructor.Server.GiftVoucher
  ( VoucherTemplate
  , parseVoucherTemplate
  , voucherSize
  , VoucherWords
  , voucherWords
  , noWords
  , VoucherProblem (..)
  , voucherProblemText
  , fillVoucher
  , voucherNeedsQr
  , lineUnits
  , slotBudget
  , voucherPage
  ) where

import qualified Data.ByteString as BS
import Data.ByteString (ByteString)
import Data.Char (GeneralCategory (..), generalCategory, isDigit, isUpper, ord)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Numeric (showFFloat)
import Swwstructor.Html (Html, elAttr, esc, htmlConcat, rawHtml, voidElAttr)
import Swwstructor.Server.InvitationArtwork (PrintSize, brandFontFaces, printSize)
import Swwstructor.Site (messagePage)
import Swwstructor.Theme (Theme)

data Slot = ForSlot | FromSlot | NoteSlot | CodeSlot | QrSlot
  deriving (Eq, Show, Enum, Bounded)

slotName :: Slot -> Text
slotName = \case
  ForSlot -> "for"
  FromSlot -> "from"
  NoteSlot -> "note"
  CodeSlot -> "code"
  QrSlot -> "qr"

data Piece = Verbatim !Text | Hole !Slot
  deriving (Eq, Show)

-- | A checked template: its print size and its text cut at the slots.
-- Construction is only through 'parseVoucherTemplate'.
data VoucherTemplate = VoucherTemplate
  { vtSize :: !PrintSize
  , vtPieces :: ![Piece]
  }

voucherSize :: VoucherTemplate -> PrintSize
voucherSize = vtSize

-- | The template is operator configuration, read once at startup; a wrong
-- one stops the server with the reason instead of failing for a customer.
parseVoucherTemplate :: ByteString -> Either Text VoucherTemplate
parseVoucherTemplate bytes
  | BS.length bytes > 16 * 1024 * 1024 = Left "the gift voucher template is larger than 16 MiB"
  | otherwise = do
      text <- either (const (Left "the gift voucher template is not UTF-8 text")) Right (TE.decodeUtf8' bytes)
      let body = T.stripStart text
      root <- case T.stripPrefix "<svg" body of
        Just rest | Just (c, _) <- T.uncons rest, c `elem` (" \t\r\n" :: String) -> Right (T.takeWhile (/= '>') rest)
        _ -> Left "the gift voucher template must begin with its <svg> element (no XML declaration or doctype), so it can also be shown inside the page"
      size <- maybe (Left "the gift voucher template's <svg> must declare its printed size, such as width=\"210mm\" height=\"148mm\"") Right $ do
        width <- lookup "width" (attributes root)
        height <- lookup "height" (attributes root)
        printSize width height
      pieces <- splitSlots body
      if Hole CodeSlot `elem` pieces
        then Right (VoucherTemplate size pieces)
        else Left "the gift voucher template has no {{code}} slot, so a printed voucher could not be redeemed"

-- Double-quoted attributes of one start tag. Enough for the root element we
-- require; anything else simply does not declare a size.
attributes :: Text -> [(Text, Text)]
attributes tag = case T.breakOn "=\"" tag of
  (_, "") -> []
  (before, rest) ->
    let name = T.takeWhileEnd (\c -> c `notElem` (" \t\r\n" :: String)) before
        (value, after) = T.breakOn "\"" (T.drop 2 rest)
     in (name, value) : attributes (T.drop 1 after)

splitSlots :: Text -> Either Text [Piece]
splitSlots text = case T.breakOn "{{" text of
  (before, "") -> Right [Verbatim before]
  (before, rest) -> do
    let (name, after) = T.breakOn "}}" (T.drop 2 rest)
    slot <- case lookup name [(slotName s, s) | s <- [minBound .. maxBound]] of
      Just s | not (T.null after) -> Right s
      _ -> Left ("the gift voucher template has an unknown slot {{" <> T.take 24 name <> "}}; the slots are {{for}}, {{from}}, {{note}}, {{code}} and {{qr}}")
    (\more -> Verbatim before : Hole slot : more) <$> splitSlots (T.drop 2 after)

-- | The three lines a buyer may write. Each may be empty: the printed line
-- then stays blank for handwriting.
data VoucherWords = VoucherWords
  { wordsFor :: !Text
  , wordsFrom :: !Text
  , wordsNote :: !Text
  }
  deriving (Eq, Show)

noWords :: VoucherWords
noWords = VoucherWords "" "" ""

data VoucherProblem
  = TooLong !Text
  | Unprintable !Text !Char
  deriving (Eq, Show)

voucherProblemText :: VoucherProblem -> Text
voucherProblemText = \case
  TooLong field -> "\x201C" <> field <> "\x201D is too long to fit on the voucher."
  Unprintable field c
    | generalCategory c `elem` [Control, Format, Surrogate, PrivateUse, NotAssigned, LineSeparator, ParagraphSeparator] ->
        "\x201C" <> field <> "\x201D contains a character the voucher cannot print."
    | otherwise -> "The voucher cannot print \x201C" <> T.singleton c <> "\x201D in \x201C" <> field <> "\x201D."

-- | Whitespace runs collapse to one space. A line may shrink to half its
-- designed size to fit; anything longer, or any character the print fonts
-- lack, is refused with the field named.
voucherWords :: Text -> Text -> Text -> Either VoucherProblem VoucherWords
voucherWords for from note = VoucherWords <$> line "For" for <*> line "From" from <*> line "Message" note
  where
    line field raw =
      let value = T.unwords (T.words raw)
       in case T.find (not . printable) value of
            Just c -> Left (Unprintable field c)
            Nothing
              | T.length value > 80 || lineUnits value > 2 * slotBudget -> Left (TooLong field)
              | otherwise -> Right value

-- Latin, Greek, Cyrillic, Vietnamese, general punctuation and currency, and
-- Japanese/Chinese: the scripts of the print fonts the server installs
-- (Cormorant Garamond, Inter and Noto Serif JP). Emoji and pictographs are
-- refused rather than printed as empty boxes.
printable :: Char -> Bool
printable c =
  generalCategory c `notElem` [Control, Format, Surrogate, PrivateUse, NotAssigned, OtherSymbol, LineSeparator, ParagraphSeparator]
    && any (\(lo, hi) -> ord c >= lo && ord c <= hi) covered
  where
    covered =
      [ (0x20, 0x7e), (0xa0, 0x24f), (0x2b0, 0x36f), (0x370, 0x3ff), (0x400, 0x52f)
      , (0x1e00, 0x1fff), (0x2010, 0x205e), (0x20a0, 0x20bf), (0x3000, 0x30ff)
      , (0x4e00, 0x9fff), (0xff01, 0xff9f) ]

-- | Each text slot is designed to hold 33 units at its template size; a unit
-- is an average lower-case letter of the serif print face, about 0.46 em
-- (measured on Cormorant Garamond SemiBold in the browser and in the PDF).
slotBudget :: Double
slotBudget = 33

-- | Approximate printed width in units. The page's preview script mirrors
-- this table so the preview shrinks a long line the way the PDF will.
lineUnits :: Text -> Double
lineUnits = sum . map width . T.unpack
  where
    width c
      | generalCategory c `elem` [NonSpacingMark, SpacingCombiningMark, EnclosingMark] = 0
      | ord c >= 0x2e80 = 2.4
      | c `elem` (" .,:;'\x2019!|ilIjtfr-\x2010" :: String) = 0.6
      | c `elem` ("MW" :: String) = 2
      | isUpper c || c `elem` ("mw@%&" :: String) = 1.5
      | isDigit c = 1.2
      | otherwise = 1

-- | Whether the template prints the voucher's own QR code.
voucherNeedsQr :: VoucherTemplate -> Bool
voucherNeedsQr = elem (Hole QrSlot) . vtPieces

-- | The template with its slots filled. Every value is escaped; a line longer
-- than its designed width shrinks to fit, never past its own line. The QR
-- slot takes the voucher's QR path ('qrUnitPath'), or stays empty without one.
fillVoucher :: VoucherTemplate -> Text -> Maybe Text -> VoucherWords -> Text
fillVoucher template code qr given = T.concat (map piece (vtPieces template))
  where
    piece (Verbatim text) = text
    piece (Hole QrSlot) = maybe "" (\d -> "<path data-slot=\"qr\" d=\"" <> T.filter (`elem` ("MHVZ0123456789. " :: String)) d <> "\"/>") qr
    piece (Hole slot) =
      let value = valueOf slot
       in "<tspan data-slot=\"" <> slotName slot <> "\"" <> fit slot value <> ">" <> xmlText value <> "</tspan>"
    valueOf = \case
      ForSlot -> wordsFor given
      FromSlot -> wordsFrom given
      NoteSlot -> wordsNote given
      CodeSlot -> code
      QrSlot -> ""
    fit CodeSlot _ = ""
    fit _ value
      | lineUnits value <= slotBudget = ""
      | otherwise = " font-size=\"" <> T.pack (showFFloat (Just 2) (slotBudget / lineUnits value) "") <> "em\""
    xmlText = T.replace ">" "&gt;" . T.replace "<" "&lt;" . T.replace "&" "&amp;"

-- | The buyer's page: the voucher itself, three lines to write and the
-- download. No explanations; the voucher shows what each line is for. The
-- inputs carry what was typed; the preview script copies them onto the
-- voucher, also after a refused download or the browser's back button.
voucherPage :: Theme -> Text -> VoucherTemplate -> Maybe Text -> (Text, Text, Text) -> Maybe Text -> Html
voucherPage theme code template qr (for, from, note) problem =
  messagePage theme Nothing "Your gift voucher" $
    htmlConcat
      [ elAttr "style" [] (rawHtml (brandFontFaces <> voucherCss))
      , elAttr "div" [("class", "sww-voucher")] (rawHtml (fillVoucher template code qr noWords))
      , maybe mempty (elAttr "p" [("class", "sww-voucher-problem"), ("role", "alert")] . esc) problem
      , elAttr "form" [("method", "post"), ("action", "/gift/" <> code <> "/voucher.pdf"), ("class", "sww-voucher-form")] $
          elAttr "div" [("class", "sww-schedfields")] (htmlConcat [field "for" "For" for, field "from" "From" from, field "note" "Message" note])
            <> elAttr "button" [("type", "submit"), ("class", "sww-buy")] (esc "Download PDF")
      , elAttr "script" [] (rawHtml previewScript)
      ]
  where
    field name label value =
      elAttr "label" [("class", "sww-schedfield")] $
        elAttr "span" [] (esc label)
          <> voidElAttr "input" [("name", name), ("value", value), ("maxlength", "80"), ("autocomplete", "off"), ("spellcheck", "false")]

voucherCss :: Text
voucherCss =
  ".sww-voucher svg{display:block;width:100%;height:auto;margin:8px 0 24px;border-radius:4px;box-shadow:0 1px 2px rgba(0,0,0,.08),0 14px 30px -16px rgba(0,0,0,.45);}"
    <> ".sww-voucher-form .sww-buy{width:auto;padding:12px 24px;}"
    <> ".sww-voucher-problem{font-weight:600;color:var(--sww-accent);}"

-- Keeps the preview in step with what is typed, shrinking long lines with the
-- same widths as 'lineUnits'.
previewScript :: Text
previewScript =
  "(function(){var f=document.querySelector('.sww-voucher-form');if(!f)return;\
  \var narrow=\" .,:;'\\u2019!|ilIjtfr-\\u2010\";\
  \function units(s){var u=0;for(var ch of s){var c=ch.codePointAt(0);\
  \if(/\\p{M}/u.test(ch))continue;if(c>=0x2e80)u+=2.4;else if(narrow.indexOf(ch)>=0)u+=0.6;\
  \else if(ch==='M'||ch==='W')u+=2;else if(/\\p{Lu}|\\p{Lt}/u.test(ch)||'mw@%&'.indexOf(ch)>=0)u+=1.5;\
  \else if(/[0-9]/.test(ch))u+=1.2;else u+=1;}return u;}\
  \function show(i){var t=document.querySelector('.sww-voucher [data-slot=\"'+i.name+'\"]');if(!t)return;\
  \var v=i.value.replace(/\\s+/g,' ').trim(),u=units(v);t.textContent=v;\
  \if(u>33)t.setAttribute('font-size',(33/u).toFixed(2)+'em');else t.removeAttribute('font-size');}\
  \f.addEventListener('input',function(e){show(e.target);});\
  \addEventListener('pageshow',function(){f.querySelectorAll('input').forEach(show);});\
  \f.querySelectorAll('input').forEach(show);})();"
