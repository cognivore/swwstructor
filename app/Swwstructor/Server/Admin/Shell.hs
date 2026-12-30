{-# LANGUAGE OverloadedStrings #-}

-- AI-assisted update (Studio navigation and controls), model GPT-6, reasoning effort unavailable.
-- | Shared admin chrome. It deliberately does not inherit a site's theme.
-- All routes, form submissions and content remain usable without JavaScript.
module Swwstructor.Server.Admin.Shell
  ( adminDoc, editorDoc, adminLoginPage, icon
  , flash, ipt, txtArea, chk, selField, hidden, btn, fieldset', orEmpty, ix
  ) where

import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import Swwstructor.Html (Html, el, elAttr, esc, htmlConcat, rawHtml, voidElAttr)
import Swwstructor.Theme (Theme)

-- The login document has neither the authenticated navigation nor the editor.
adminDoc, editorDoc :: Text -> Html -> Html
adminDoc = studioDoc False
editorDoc = studioDoc True

studioDoc :: Bool -> Text -> Html -> Html
studioDoc editing title content =
  document title "studio" (["shell", "operations"] <> ["editor" | editing]) $
    elAttr "a" [("class", "studio-skip"), ("href", "#studio-content")] (esc "Skip to content")
    <> navigation
    <> elAttr "div" [("class", "studio-shade"), ("aria-hidden", "true")] mempty
    <> toolbar title
    <> elAttr "main" [("id", "studio-content"), ("tabindex", "-1")] content
    <> commandPalette
    <> confirmDialog
    <> elAttr "div" [("id", "studio-toast"), ("role", "status")] mempty

document :: Text -> Text -> [Text] -> Html -> Html
document title bodyClass assets body =
  rawHtml "<!DOCTYPE html>"
    <> elAttr "html" [("lang", "en")] (
         el "head" (htmlConcat
          [ voidElAttr "meta" [("charset", "utf-8")]
          , voidElAttr "meta" [("name", "viewport"), ("content", "width=device-width, initial-scale=1")]
          , voidElAttr "meta" [("name", "robots"), ("content", "noindex,nofollow,noarchive")]
          , voidElAttr "meta" [("name", "referrer"), ("content", "same-origin")]
          , el "title" (esc (title <> " · Studio"))
          , htmlConcat [voidElAttr "link" [("rel", "stylesheet"), ("href", "/admin/assets/" <> name <> ".css")] | name <- assets]
          , htmlConcat [elAttr "script" [("defer", ""), ("src", "/admin/assets/" <> name <> ".js")] mempty | name <- assets]
          ])
        <> elAttr "body" [("class", bodyClass)] body)

brand :: Html
brand = elAttr "span" [("class", "studio-brand")] (mark <> esc "Studio")
  where
    mark = rawHtml
      "<svg aria-hidden=\"true\" viewBox=\"0 0 32 32\" width=\"32\" height=\"32\" fill=\"currentColor\">\
      \<path d=\"M2 15C2 7 7 2 15 2h15c0 6-4 9-10 9h-5c-5 0-9 1-13 4ZM30 17c0 8-5 13-13 13H2c0-6 4-9 10-9h5c5 0 9-1 13-4Z\"/>\
      \<path d=\"M3 20c3-5 7-7 13-7h5l8-1c-3 5-7 7-13 7h-5l-8 1Z\"/></svg>"

-- Every navigation item also appears in the command palette. These keywords
-- let someone reach a screen using their own language, including older names.
navigation :: Html
navigation =
  elAttr "aside" [("id", "studio-rail"), ("class", "studio-rail"), ("aria-label", "Studio navigation")] $
    elAttr "div" [("class", "studio-rail-head")] (
      elAttr "a" [("href", "/admin"), ("aria-label", "Studio overview")] brand
      <> elAttr "a" [("class", "studio-close-nav"), ("href", "#studio-content"), ("aria-label", "Close navigation")] (icon "close"))
    <> elAttr "nav" [("aria-label", "Studio")] (htmlConcat
      [ link "overview" "/admin" "Overview" "home dashboard today"
      , link "insights" "/admin/insights" "Insights" "analytics traffic visits page views reports"
      , group "Website"
      , link "pages" "/admin#pages" "Pages" "website content edit pages"
      , link "blocks" "/admin/template" "Shared blocks" "templates partials reusable header footer"
      , link "media" "/admin/media" "Media" "upload photos images assets library"
      , link "theme" "/admin/theme" "Theme" "design style colours colors typography fonts"
      , link "history" "/admin/history" "Version history" "undo restore recover revisions changes"
      , group "Business"
      , link "bookings" "/admin/bookings" "Bookings" "calendar classes appointments schedule tickets reservations"
      , link "checkouts" "/admin/checkouts" "Checkouts" "sales payments orders held places"
      , link "invitations" "/admin/invitations" "Invitations" "partners referrals marketing friends QR"
      , link "venues" "/admin/venues" "Venues" "address book location kitchens studio"
      , link "stripe" "/admin/stripe" "Shop & Stripe" "products catalogue pricing integration"
      ])
    <> elAttr "div" [("class", "studio-rail-foot")] (
      link "settings" "/admin#site-details" "Site details" "settings metadata description title SEO"
      <> elAttr "form" [("action", "/admin/logout"), ("method","post")]
          (elAttr "button" [("type","submit"), ("class","studio-logout")] (icon "logout" <> esc "Sign out")))
  where
    group = elAttr "div" [("class", "studio-group")] . esc
    link glyph path label terms =
      elAttr "a" [("href", path), ("data-route", glyph), ("data-keywords", terms)] (icon glyph <> esc label)

toolbar :: Text -> Html
toolbar title =
  elAttr "header" [("class", "studio-toolbar")] (htmlConcat
    [ elAttr "a" [("class", "studio-menu"), ("href", "#studio-rail"), ("aria-label", "Open navigation"), ("aria-controls", "studio-rail")] (icon "menu")
    , elAttr "span" [("class", "studio-title")] (esc title)
    , elAttr "button"
        [ ("class", "studio-search"), ("type", "button"), ("hidden", "")
        , ("aria-label", "Search or jump to…"), ("aria-haspopup", "dialog")
        , ("aria-controls", "studio-commands"), ("aria-keyshortcuts", "Meta+k Control+k")
        ]
        (icon "search" <> el "span" (esc "Search or jump to…") <> elAttr "kbd" [("aria-hidden", "true")] (esc "Ctrl K"))
    , elAttr "a" [("class", "studio-view"), ("href", "/"), ("target", "_blank"), ("rel", "noopener"), ("aria-label", "View site in a new tab")]
        (el "span" (esc "View site") <> icon "arrow-up-right")
    ])

commandPalette :: Html
commandPalette =
  elAttr "dialog" [("id", "studio-commands"), ("aria-label", "Search and run commands")] (htmlConcat
    [ elAttr "div" [("class", "studio-query")] (
        icon "search" <> voidElAttr "input"
          [ ("type", "text"), ("id", "studio-query"), ("autocomplete", "off"), ("autofocus", ""), ("maxlength", "180")
          , ("spellcheck", "false"), ("role", "combobox"), ("aria-expanded", "true")
          , ("aria-label", "Search pages, sections and actions"), ("aria-autocomplete", "list")
          , ("aria-controls", "studio-results"), ("placeholder", "Search pages, sections and actions…")
          ]
        <> elAttr "button" [("type", "button"), ("class", "quiet"), ("aria-label", "Close search")] (icon "close"))
    , elAttr "div" [("id", "studio-results"), ("role", "listbox"), ("aria-label", "Commands")] mempty
    , elAttr "div" [("id", "studio-search-note"), ("role", "status")] mempty
    , elAttr "div" [("id", "studio-search-status"), ("class", "studio-sr"), ("role", "status")] mempty
    , elAttr "div" [("class", "studio-command-help")] (
        el "span" (el "kbd" (esc "↑") <> el "kbd" (esc "↓") <> esc " Move")
        <> el "span" (el "kbd" (esc "Enter") <> esc " Open")
        <> el "span" (el "kbd" (esc "Esc") <> esc " Close"))
    ])

confirmDialog :: Html
confirmDialog =
  elAttr "dialog" [("id", "studio-confirm"), ("aria-labelledby", "studio-confirm-title")] $
    elAttr "form" [("method", "dialog")] (
      elAttr "h2" [("id", "studio-confirm-title")] mempty
      <> elAttr "div" [("class", "actions")] (
           elAttr "button" [("type", "submit"), ("autofocus", ""), ("value", "cancel")] (esc "Go back")
        <> elAttr "button" [("type", "submit"), ("class", "danger"), ("value", "confirm")] (esc "Confirm")))

adminLoginPage :: Theme -> Maybe Text -> Html
adminLoginPage _ failure =
  document "Sign in" "studio-login" ["shell"] $
    el "main" (
      elAttr "div" [("class", "studio-login-art")] (brand <> loginArt)
      <> elAttr "div" [("class", "studio-login-box")] (
        elAttr "form" [("method", "post"), ("action", "/admin/login")] (htmlConcat
          [ elAttr "div" [("class", "studio-login-host")] (icon "globe" <> el "span" (esc "Site administration"))
          , el "h1" (esc "Sign in to Studio")
          , maybe mempty (elAttr "p" [("class", "flash error"), ("role", "alert")] . esc) failure
          , elAttr "label" [("for", "studio-password")] (esc "Admin password")
          , elAttr "div" [("class", "studio-password")] (
              voidElAttr "input"
                [ ("id", "studio-password"), ("name", "password"), ("type", "password")
                , ("autocomplete", "current-password"), ("required", ""), ("autofocus", "")
                ]
              <> elAttr "button" [("class", "quiet"), ("type", "button"), ("hidden", ""), ("aria-label", "Show password")] (icon "eye"))
          , elAttr "button" [("class", "primary"), ("type", "submit")] (esc "Sign in" <> icon "arrow-right")
          , elAttr "a" [("href", "/")] (esc "Back to site" <> icon "arrow-up-right")
          ])))

-- A repeated quarter-turn motif, drawn here to keep sign-in self-contained.
loginArt :: Html
loginArt = rawHtml
  "<svg class=\"studio-print\" viewBox=\"0 0 400 400\" aria-hidden=\"true\">\
  \<defs><g id=\"studio-arc\"><path d=\"M0 200A200 200 0 0 1 200 0v43A157 157 0 0 0 43 200Z\" fill=\"#94c7af\"/>\
  \<path d=\"M59 200A141 141 0 0 1 200 59v43a98 98 0 0 0-98 98Z\" fill=\"#dcf5ae\"/>\
  \<path d=\"M118 200a82 82 0 0 1 82-82v82Z\" fill=\"#418571\"/></g></defs>\
  \<use href=\"#studio-arc\"/><use href=\"#studio-arc\" transform=\"translate(400 200) rotate(180)\"/>\
  \<use href=\"#studio-arc\" transform=\"translate(0 200)\"/><use href=\"#studio-arc\" transform=\"translate(400 400) rotate(180)\"/></svg>"

-- | Compact, decorative strokes. Icon-only controls supply their own label.
icon :: Text -> Html
icon name = elAttr "svg"
  [ ("viewBox", "0 0 24 24"), ("class", "studio-icon"), ("width", "19"), ("height", "19")
  , ("fill", "none"), ("stroke", "currentColor"), ("stroke-width", "1.75")
  , ("stroke-linejoin", "round"), ("stroke-linecap", "round"), ("aria-hidden", "true")
  ] (elAttr "path" [("d", path)] mempty)
  where
    path = case name of
      "overview" -> "M3 3h7v7H3zM14 3h7v7h-7zM3 14h7v7H3zM14 14h7v7h-7z"
      "insights" -> "M3 3v18h18M8 16v-5m5 5V5m5 11V9"
      "pages" -> "M6 3h8l5 5v13H5V3zM14 3v6h5M9 13h6m-6 4h4"
      "blocks" -> "m12 2 10 5-10 5L2 7zM2 12l10 5 10-5M2 17l10 5 10-5"
      "media" -> "M5 4h14a2 2 0 0 1 2 2v12a2 2 0 0 1-2 2H5a2 2 0 0 1-2-2V6a2 2 0 0 1 2-2ZM3 17l5-5 4 4 4-4 5 5M15 8.5a1.5 1.5 0 1 1-3 0 1.5 1.5 0 0 1 3 0Z"
      "theme" -> "M12 3a9 9 0 1 0 0 18c5 0-2-6 4-6h2c6 0 4-12-6-12ZM7 10h.1M11 7.5h.1M16 9h.1M7 15h.1"
      "history" -> "M3 4v5h5M4 9a9 9 0 1 1 1 9M12 7v5l3 2"
      "bookings" -> calendar
      "calendar" -> calendar
      "checkouts" -> "M5 3h14v18l-3-2-4 2-4-2-3 2zM9 8h6m-6 4h6m-6 4h3"
      "invitations" -> "M3 6h18v13H3zM3 6l9 7 9-7"
      "venues" -> "M20 10c0 6-8 12-8 12S4 16 4 10a8 8 0 1 1 16 0ZM15 10a3 3 0 1 1-6 0 3 3 0 0 1 6 0Z"
      "stripe" -> "M3 5h18v14H3zM3 10h18M7 15h3"
      "settings" -> "M3 6h10m4 0h4M3 12h3m4 0h11M3 18h10m4 0h4M17 6a2 2 0 1 1-4 0 2 2 0 0 1 4 0ZM10 12a2 2 0 1 1-4 0 2 2 0 0 1 4 0ZM17 18a2 2 0 1 1-4 0 2 2 0 0 1 4 0Z"
      "logout" -> "M10 4H4v16h6m5-13 5 5-5 5M9 12h11"
      "globe" -> "M22 12a10 10 0 1 1-20 0 10 10 0 0 1 20 0ZM2 12h20M12 2q-9 10 0 20 9-10 0-20Z"
      "search" -> "M17 10a7 7 0 1 1-14 0 7 7 0 0 1 14 0Zm-2 5 6 6"
      "plus" -> "M5 12h14M12 5v14"
      "arrow-right" -> "M3 12h18m-7-7 7 7-7 7"
      "arrow-up-right" -> "M5 19 19 5M7 5h12v12"
      "copy" -> "M9 9h12v12H9zM15 6V3H3v12h3"
      "download" -> "M12 3v13m-5-5 5 5 5-5M4 16v5h16v-5"
      "check" -> "m4 12 5 5L20 6"
      "edit" -> "M4 16 17 3l4 4L8 20l-5 1zM14 6l4 4"
      "trash" -> "M3 6h18m-15 0 1 15h10l1-15M9 6V3h6v3m-5 4v7m4-7v7"
      "close" -> "M5 5l14 14M5 19 19 5"
      "menu" -> "M3 6h18M3 12h18M3 18h18"
      "eye" -> "M2 12Q12-4 22 12 12 28 2 12ZM15 12a3 3 0 1 1-6 0 3 3 0 0 1 6 0Z"
      "alert" -> "M12 3 2 21h20ZM12 9v5m0 3v.2"
      "more" -> "M5 12h.5m6.5 0h.5m6.5 0h.5"
      _ -> "M6 12h12"
    calendar = "M5 5h14a2 2 0 0 1 2 2v12a2 2 0 0 1-2 2H5a2 2 0 0 1-2-2V7a2 2 0 0 1 2-2ZM8 3v4m8-4v4M3 10h18M8 15h3"

flash :: Maybe Text -> Html
flash = maybe mempty (elAttr "div" [("class", "flash"), ("role", "status")] . esc)

-- Wrapped labels stay unique even when list rows or a form are repeated.
field :: Text -> Html -> Html
field label input = elAttr "label" [("class", "field")] (el "span" (esc label) <> input)

ipt :: Text -> Text -> Text -> Text -> Html
ipt typ name label value = field label $
  voidElAttr "input" ([("type", typ), ("name", name), ("value", value), ("autocomplete", "off")] <> [("step","any") | typ == "number"])

txtArea :: Text -> Text -> Text -> Html
txtArea name label value = field label $ elAttr "textarea" [("name", name)] (esc value)

chk :: Text -> Text -> Bool -> Html
chk name label on = elAttr "label" [("class", "inline")] $
  voidElAttr "input" ([("type", "checkbox"), ("name", name), ("value", "on")] <> [("checked", "checked") | on])
  <> el "span" (esc label)

selField :: Text -> Text -> [(Text, Text)] -> Text -> Html
selField name label opts selected = field label $
  elAttr "select" [("name", name)] $ htmlConcat
    [ elAttr "option" ([("value", value)] <> [("selected", "selected") | value == selected]) (esc item)
    | (value, item) <- opts
    ]

hidden :: Text -> Text -> Html
hidden name value = voidElAttr "input" [("type", "hidden"), ("name", name), ("value", value)]

btn :: Text -> Text -> Text -> Html
btn variant action label =
  elAttr "button" [("class", variant), ("type", "submit"), ("name", "action"), ("value", action)] (esc label)

fieldset' :: Text -> Html -> Html
fieldset' legend inner = el "fieldset" (el "legend" (esc legend) <> inner)

orEmpty :: Maybe Text -> Text
orEmpty = fromMaybe ""

ix :: Text -> Int -> Text -> Text
ix listName i f = listName <> "-" <> T.pack (show i) <> "-" <> f
