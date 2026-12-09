{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Control.Monad (unless)
import qualified Data.ByteString as BS
import Data.Either (isLeft, isRight)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Swwstructor.Server.GiftVoucher
import Swwstructor.Server.InvitationArtwork (encodeQr, newArtworkRenderer, parseQrMatrix, printHeight, printWidth, qrUnitPath, renderPrintPdf)
import System.Environment (getArgs)
import System.Exit (die)
import System.FilePath (takeDirectory, (</>))

main :: IO ()
main = do
  let check label condition = unless condition (die label)
      template body = TE.encodeUtf8 ("<svg xmlns=\"http://www.w3.org/2000/svg\" width=\"210mm\" height=\"148mm\" viewBox=\"0 0 1491 1051\">" <> body <> "</svg>")
      slots = "<text>{{for}}</text><text>{{from}}</text><text>{{note}}</text><text stroke-width=\"2\">{{code}}</text>"
  check "A template without a printed size is refused"
    (isLeft (parseVoucherTemplate "<svg viewBox=\"0 0 10 10\"><text>{{code}}</text></svg>"))
  check "A size that is not in millimetres is refused"
    (isLeft (parseVoucherTemplate "<svg width=\"1491\" height=\"1055\"><text>{{code}}</text></svg>"))
  check "An XML declaration is refused, since the page shows the template inline"
    (isLeft (parseVoucherTemplate ("<?xml version=\"1.0\"?>" <> template slots)))
  check "An unknown slot is refused" (isLeft (parseVoucherTemplate (template "<text>{{to}}</text><text>{{code}}</text>")))
  check "An unclosed slot is refused" (isLeft (parseVoucherTemplate (template "<text>{{code}}</text><text>{{for</text>")))
  check "A template without the code is refused" (isLeft (parseVoucherTemplate (template "<text>{{for}}</text>")))
  check "Text that is not UTF-8 is refused" (isLeft (parseVoucherTemplate (template "<text>{{code}}</text>" <> BS.pack [0xff])))
  parsed <- either (die . T.unpack) pure (parseVoucherTemplate (template slots))
  check "The printed size comes from the root element"
    (printWidth (voucherSize parsed) == "210mm" && printHeight (voucherSize parsed) == "148mm")
  check "Whitespace collapses and every line may stay empty"
    (fmap (\w -> fillVoucher parsed "K7Q2-M4XW" Nothing w) (voucherWords "  Ann \t Lee " "" "")
      == Right (TE.decodeUtf8 (template "<text><tspan data-slot=\"for\">Ann Lee</tspan></text><text><tspan data-slot=\"from\"></tspan></text><text><tspan data-slot=\"note\"></tspan></text><text stroke-width=\"2\"><tspan data-slot=\"code\">K7Q2-M4XW</tspan></text>")))
  case voucherWords "<Emilie & 友達>" "Zoë Ångström-Łukasz" "山田花子より" of
    Left problem -> die ("Ordinary names were refused: " <> show problem)
    Right written -> do
      let svg = fillVoucher parsed "K7Q2-M4XW" Nothing written
      check "Typed text is escaped" ("&lt;Emilie &amp; 友達&gt;" `T.isInfixOf` svg && not ("<Emilie" `T.isInfixOf` svg))
      check "Accented and Japanese text is kept" (all (`T.isInfixOf` svg) ["Zoë Ångström-Łukasz", "山田花子より"])
      check "The code is filled in" ("<tspan data-slot=\"code\">K7Q2-M4XW</tspan>" `T.isInfixOf` svg)
      check "Short lines keep the template's size" (not ("font-size" `T.isInfixOf` svg))
  let long = T.replicate 54 "a"
  case voucherWords long "" "" of
    Left problem -> die ("A line one and a half times the slot was refused: " <> show problem)
    Right written -> check "A long line shrinks to fit its slot"
      ("<tspan data-slot=\"for\" font-size=\"0.61em\">" `T.isInfixOf` fillVoucher parsed "K7Q2-M4XW" Nothing written)
  check "A slot holds 33 average letters" (lineUnits (T.replicate 33 "a") == slotBudget)
  check "Capitals and Japanese count wider than lower case"
    (lineUnits "ANNA" > lineUnits "anna" && lineUnits "山田" > lineUnits "ab")
  check "A line too long even at half size is refused, naming the field"
    (voucherWords "" (T.replicate 67 "a") "" == Left (TooLong "From"))
  check "Emoji are refused rather than printed as empty boxes"
    (voucherWords "" "" "Happy birthday \x1F382" == Left (Unprintable "Message" '\x1F382'))
  check "Control and invisible characters are refused"
    (isLeft (voucherWords "Ann\x0007" "" "") && isLeft (voucherWords "" "Ann\x202E" ""))
  check "Scripts the print fonts lack are refused" (isLeft (voucherWords "\x05D3\x05E0\x05D4" "" ""))
  check "Greek, Cyrillic and Vietnamese are printable"
    (isRight (voucherWords "Ελένη" "Анна" "Nguyễn"))
  check "Refusals explain themselves"
    (voucherProblemText (Unprintable "Message" '\x1F382') == "The voucher cannot print \x201C\x1F382\x201D in \x201CMessage\x201D."
      && "too long" `T.isInfixOf` voucherProblemText (TooLong "For"))
  let qrTemplate = template "<text>{{code}}</text><g transform=\"translate(1133 719) scale(203)\">{{qr}}</g>"
  withQr <- either (die . T.unpack) pure (parseVoucherTemplate qrTemplate)
  check "A template may carry the voucher's own QR code" (voucherNeedsQr withQr && not (voucherNeedsQr parsed))
  matrix <- either (die . show) pure (parseQrMatrix (T.unlines [T.concat [if (r + c) `mod` 2 == 0 then "##" else "  " | c <- [0 .. 20 :: Int]] | r <- [0 .. 20 :: Int]]))
  let drawn = qrUnitPath matrix
  check "The QR path fills the unit square with exact shared edges"
    ("M0.00000 0.00000H0.04762V0.04762H0.00000Z" `T.isPrefixOf` drawn && "V1.00000H0.95238Z" `T.isSuffixOf` drawn)
  check "The QR slot takes the path, and nothing but path data"
    (("<path data-slot=\"qr\" d=\"" <> drawn <> "\"/>") `T.isInfixOf` fillVoucher withQr "K7Q2-M4XW" (Just drawn) noWords
      && not ("<script" `T.isInfixOf` fillVoucher withQr "K7Q2-M4XW" (Just "M0 0<script>") noWords)
      && not ("data-slot=\"qr\"" `T.isInfixOf` fillVoucher withQr "K7Q2-M4XW" Nothing noWords))
  args <- getArgs
  case args of
    [] -> pure ()
    ["--render", templateFile, out] -> do
      bytes <- BS.readFile templateFile
      real <- either (die . T.unpack) pure (parseVoucherTemplate bytes)
      sample <- either (die . show) pure (voucherWords "Ann Lee" "Sam & the kitchen team" "Happy birthday! Enjoy the mochi.")
      renderer <- newArtworkRenderer (takeDirectory out </> "voucher-tmp")
      qrPath <- if voucherNeedsQr real
        then either (die . show) (pure . Just . qrUnitPath) =<< encodeQr "https://okashi-school.com/redeem#booking=K7Q2-M4XW"
        else pure Nothing
      pdf <- renderPrintPdf renderer (voucherSize real) (fillVoucher real "K7Q2-M4XW" qrPath sample)
      either (die . show) (BS.writeFile out) pdf
    _ -> die "Usage: gift-voucher-test [--render TEMPLATE OUTPUT.pdf]"
  putStrLn "Gift voucher checks passed"
