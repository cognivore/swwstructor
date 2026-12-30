{-# LANGUAGE OverloadedStrings #-}

-- | The small prose dialect shared by the editor, public pages and calendar
-- descriptions. Text and HTML interpret the same inline marks.
module Webmonad.Contrib.Markdown
  ( markdownProse
  , markdownInline
  , markdownPlain
  , markdownLabel
  , safeHref
  ) where

import Data.Char (isDigit)
import Data.List (intersperse)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Lazy as TL
import qualified Data.Text.Lazy.Builder as Builder
import Webmonad.Contrib.Html (Html, el, elAttr, esc, htmlConcat, rawHtml)

-- | Neutralise dangerous URL schemes in owner/adapter-supplied hrefs and image
-- sources. Whitespace/control characters are stripped for the check (browsers
-- ignore them in schemes), so @"java\\tscript:"@ and case tricks are caught.
-- Defence in depth — the adapter path can ingest external content.
safeHref :: Text -> Text
safeHref h =
  let probe = T.toLower (T.filter (> ' ') h)
   in if any (`T.isPrefixOf` probe) ["javascript:", "vbscript:", "data:"]
        then "#"
        else h

-- ---------------------------------------------------------------------------
-- Markdown (the small subset an owner types into a prose box)
-- ---------------------------------------------------------------------------

-- | Render an owner's prose as HTML. A blank line starts a new paragraph, a
-- single newline is a line break, lines opening with @-@ \/ @*@ \/ @+@ (or
-- @1.@) become a list, and @[text](url)@, @**bold**@, @*italic*@ and @***both***@ work
-- inline; a backslash escapes any of @\\ [ ] * - + . ( )@. Everything else is literal
-- text. Every scrap still goes through 'esc' and every href through 'safeHref',
-- so this stays as injection-safe as the plain 'esc' it replaces.
--
-- The @cls@ is the class the paragraphs carry, so the same renderer serves both
-- the body ('paragraph') and the standfirst ('subhead').
markdownProse :: Text -> Text -> Html
markdownProse cls = htmlConcat . map (mdBlockHtml cls) . mdGroup . T.lines . T.replace "\r" ""

-- | A paragraph (its lines) or a list (ordered?, its items).
data MdBlock = MdPara [Text] | MdList Bool [Text]

mdGroup :: [Text] -> [MdBlock]
mdGroup [] = []
mdGroup (l : ls)
  | T.null (T.strip l) = mdGroup ls
  | Just (ord, item) <- mdBullet l =
      let (items, rest) = spanItems ord ls
       in MdList ord (item : items) : mdGroup rest
  | otherwise =
      let (cont, rest) = break (\x -> T.null (T.strip x) || isBullet x) ls
       in MdPara (l : cont) : mdGroup rest
  where
    isBullet x = case mdBullet x of Just _ -> True; Nothing -> False
    spanItems ord (x : xs) | Just (o, i) <- mdBullet x, o == ord =
      let (is, rest) = spanItems ord xs in (i : is, rest)
    spanItems _ xs = ([], xs)

-- | @Just (ordered?, the item's text)@ when the line opens a list item.
mdBullet :: Text -> Maybe (Bool, Text)
mdBullet ln
  | any (`T.isPrefixOf` t) ["- ", "* ", "+ "] = Just (False, T.stripStart (T.drop 2 t))
  | not (T.null digits), Just item <- T.stripPrefix ". " afterDigits = Just (True, T.stripStart item)
  | not (T.null digits), Just item <- T.stripPrefix ") " afterDigits = Just (True, T.stripStart item)
  | otherwise = Nothing
  where
    t = T.stripStart ln
    (digits, afterDigits) = T.span isDigit t

mdBlockHtml :: Text -> MdBlock -> Html
mdBlockHtml cls (MdPara ls) =
  elAttr "p" [("class", cls)] (htmlConcat (intersperse (rawHtml "<br>") (map markdownInline ls)))
mdBlockHtml _ (MdList ord items) =
  elAttr (if ord then "ol" else "ul") [("class", "sww-list")] (htmlConcat (map (el "li" . markdownInline) items))

-- | Render an inline field without creating a surrounding paragraph.
markdownInline :: Text -> Html
markdownInline = inline esc (el "strong") (el "em") anchor
  where
    anchor url = elAttr "a" [("class", "sww-link"), ("href", safeHref url)]

-- | Inline marks as plain text for a calendar or notification. Links retain
-- the address in parentheses, as in the original content format.
markdownPlain :: Text -> Text
markdownPlain = TL.toStrict . Builder.toLazyText . inline Builder.fromText id id link
  where
    link url label = label <> " (" <> Builder.fromText url <> ")"

-- | A compact label for a dashboard or navigation control. Keep the visible
-- link text without appending the address used by calendar descriptions.
markdownLabel :: Text -> Text
markdownLabel = TL.toStrict . Builder.toLazyText . inline Builder.fromText id id (const id)

data Mark = Strong | Italic deriving (Eq)
data Token = Literal !Text | Stars !Int | Link !Text !Text

-- A link's label is another inline field, with nested anchors disabled.
-- At most one of each emphasis mark can be open simultaneously. Close any
-- pending marks before opening new ones in the same run, so adjacent styled
-- spans and nested emphasis both survive a visual editor round trip.
inline :: Monoid a => (Text -> a) -> (a -> a) -> (a -> a) -> (Text -> a -> a) -> Text -> a
inline literal bold italic link = render True
  where
    render allowLinks = go [] mempty . tokens allowLinks
    go [] acc [] = acc
    go ((mark, before) : outer) acc [] =
      go outer (before <> literal (stars (size mark)) <> acc) []
    go opened acc (Literal t : rest) = go opened (acc <> literal t) rest
    go opened acc (Link label url : rest) =
      go opened (acc <> link url (render False label)) rest
    go opened acc (Stars n : rest) = marks n opened acc rest
    marks 0 opened acc rest = go opened acc rest
    marks n ((mark, before) : outer) acc rest
      | n >= size mark && not (mark == Italic && n == 2) =
          marks (n - size mark) outer (before <> apply mark acc) rest
    marks 3 [] acc rest = go [(Italic, mempty), (Strong, acc)] mempty rest
    marks n opened acc rest
      | n == 2, all ((/= Strong) . fst) opened = go ((Strong, acc) : opened) mempty rest
      | n == 1, all ((/= Italic) . fst) opened = go ((Italic, acc) : opened) mempty rest
      | otherwise = go opened (acc <> literal (stars n)) rest
    apply Strong = bold
    apply Italic = italic
    size Strong = 2
    size Italic = 1
    stars n = T.replicate n "*"

-- Scan each field before interpreting its marks. Escapes produce literals,
-- including inside a link label. An unmatched '[' need not cause repeated
-- scans of the same suffix.
tokens :: Bool -> Text -> [Token]
tokens allowLinks = scan
  where
    marker c = c == '\\' || c == '*' || (allowLinks && c == '[')
    scan input =
      let (plain, rest) = T.break marker input
          prefix = if T.null plain then id else (Literal plain :)
       in prefix $ case T.uncons rest of
            Nothing -> []
            Just ('\\', more) -> case T.uncons more of
              Just (c, later) | c `T.elem` "\\[]*-+.() " -> Literal (T.singleton c) : scan later
              _ -> Literal "\\" : scan more
            Just ('*', _) ->
              let (run, later) = T.span (== '*') rest
               in Stars (T.length run) : scan later
            Just ('[', more) -> case splitUnescaped ']' more of
              Nothing -> Literal "[" : tokens False more
              Just (label, after)
                | not (T.null label), Just url <- T.stripPrefix "(" after ->
                    case splitUnescaped ')' url of
                      Just (href, later) -> Link label (unescapeUrl (T.strip href)) : scan later
                      Nothing -> Literal "[" : tokens False more
                | otherwise -> Literal "[" : (tokens False label <> (Literal "]" : scan after))
            Just (c, more) -> Literal (T.singleton c) : scan more

-- Find the first delimiter that is not protected by an odd number of
-- backslashes. The original spelling is kept for the next interpreter.
splitUnescaped :: Char -> Text -> Maybe (Text, Text)
splitUnescaped delimiter input = seek 0 input
  where
    seek n t =
      let (plain, rest) = T.break (\c -> c == delimiter || c == '\\') t
          end = n + T.length plain
       in case T.uncons rest of
            Just ('\\', more) -> seek (end + 2) (T.drop 1 more)
            Just (_, later) -> Just (T.take end input, later)
            Nothing -> Nothing

-- Preserve URL spelling except for explicitly escaped parentheses or slashes.
unescapeUrl :: Text -> Text
unescapeUrl = T.concat . go
  where
    go input =
      let (plain, rest) = T.break (== '\\') input
       in plain : case T.uncons rest of
            Nothing -> []
            Just (_, more) -> case T.uncons more of
              Just (c, later) | c `T.elem` "\\()" -> T.singleton c : go later
              _ -> "\\" : go more
