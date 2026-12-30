{-# LANGUAGE OverloadedStrings #-}

-- AI-assisted update (invitation admin), model GPT-6, reasoning effort unavailable.
-- | Safe presentation projections. Routes retain authority over invitation
-- lookup, price, expiry, CSRF, purchases and the canonical bearer URL.
module Swwstructor.Server.InvitationView
  ( InvitationLanding (..)
  , InvitationEvent (..)
  , InvitationRow (..)
  , InvitationForm (..)
  , InvitationDetail (..)
  , InvitationSaleRow (..)
  , invitationLandingPage
  , invitationsPage
  , invitationsPageFor
  , invitationDetailPage
  ) where

import Data.Text (Text)
import qualified Data.Text as T
import Data.List (sortOn)
import qualified Data.Map.Strict as M
import Data.Maybe (isJust, isNothing)
import Data.Ord (Down (..))
import Swwstructor.Html
import Swwstructor.Money (Price (..), cents, centsInt, formatPrice)
import Swwstructor.Server.Admin.Shell (adminDoc, icon)
import Swwstructor.Server.Admin.Operations (listTools, linkedMetric, metric, copyField, copyCode, timestamp, draftAlert)
import Swwstructor.Server.InvitationArtwork (brandFontFaces)
import Swwstructor.Theme (Theme (..), themeCss)

data InvitationLanding = InvitationLanding
  { ilInviter :: !Text
  , ilPrice :: !Price
  , ilEvent :: !(Maybe InvitationEvent)
  , ilOriginalSlot :: !(Maybe Text)
  , ilDates :: ![(Text, InvitationEvent)]
  , ilCheckoutAction :: !Text
  , ilMessage :: !(Maybe Text)
  , ilAvailable :: !Bool
  , ilCsrf :: !Text
  }

data InvitationEvent = InvitationEvent
  { ieWhen :: !Text
  , ieVenue :: !Text
  , ieWhere :: !Text
  , ieDescription :: !Text
  }

data InvitationRow = InvitationRow
  { irName :: !Text
  , irTier :: !Text
  , irScope :: !Text
  , irEnabled :: !Bool
  , irPurchases :: !Int
  , irGross :: !Price
  , irFee :: !Price
  , irDetailHref :: !Text
  }

-- An unaccepted form is scoped to its POST response. In particular, there is
-- no bearer URL, CSRF field, payment credential or persistence in this type.
data InvitationForm = InvitationForm
  { ifName :: !Text
  , ifTotal :: !Text
  , ifFee :: !Text
  , ifScope :: !Text
  , ifSlot :: !Text
  }

data InvitationSaleRow = InvitationSaleRow
  { isrPurchasedAt :: !Text
  , isrCode :: !Text
  , isrPaymentReference :: !Text
  , isrStatus :: !Text
  , isrPrice :: !Price
  , isrFee :: !Price
  }

data InvitationDetail = InvitationDetail
  { idName :: !Text
  , idTier :: !Text
  , idScope :: !Text
  , idEnabled :: !Bool
  , idShareUrl :: !Text
  , idPngUrl :: !Text
  , idPdfUrl :: !Text
  , idPersonalPngUrl :: !Text
  , idPersonalPdfUrl :: !Text
  , idDisableAction :: !Text
  , idDeleteAction :: !Text
  , idPurchases :: !Int
  , idGross :: !Price
  , idFee :: !Price
  , idCsrf :: !Text
  , idSales :: ![InvitationSaleRow]
  }

-- Deliberately independent of the normal public page shell: no analytics or
-- remote fonts/assets are requested while a bearer URL is in the address bar.
invitationLandingPage :: Theme -> InvitationLanding -> Html
invitationLandingPage theme value = privateDoc ("An invitation from " <> ilInviter value <> " — Okashi School") (themeCss theme <> landingCss) $
  elAttr "main" [("class","invitation")] $
    elAttr "article" [("class","invitation-card")] $
      htmlConcat
        [ elAttr "a" [("class","invitation-brand"),("href","/"),("rel","noreferrer")] (esc "Okashi School")
        , el "h1" (esc ("and " <> ilInviter value <> " invite you to a mochi-making class"))
        , elAttr "p" [("class","invitation-intro")] (esc (maybe "Buy a ticket now and choose your class date later." (\event -> "Learn mochi making at " <> ieVenue event <> ".") (ilEvent value)))
        , case ilEvent value of
            Nothing -> mempty
            Just event -> htmlConcat
              [ elAttr "p" [("class","invitation-event")] (esc (ieWhen event))
              , elAttr "p" [("class","invitation-location")] (esc (ieWhere event))
              , if T.null (ieDescription event) then mempty else elAttr "p" [("class","invitation-description")] (esc (ieDescription event))
              ]
        , elAttr "p" [("class","invitation-price")] (esc (formatPrice (ilPrice value) <> " per person"))
        , maybe mempty (elAttr "p" [("class","invitation-message"),("role","status")] . esc) (ilMessage value)
        , if ilAvailable value
            then htmlConcat
              [ case primaryDate of
                  Just (sid, _) -> checkoutButton (Just sid) ("Book this class for " <> amount)
                  Nothing -> mempty
              , if null otherDates then mempty else elAttr "section" [("class","invitation-dates"),("aria-label","Available class dates")] $
                  el "h2" (esc "Next available dates, same invitation price")
                  <> htmlConcat (map dateCard otherDates)
              , if isNothing (ilOriginalSlot value)
                  then elAttr "section" [("class","invitation-gift")] $
                    el "h2" (esc "Choose the date later")
                    <> el "p" (esc "Keep your ticket or give it to a friend. All tickets are transferable.")
                    <> checkoutButton Nothing ("Buy a transferable ticket for " <> amount)
                  else mempty
              ]
            else el "p" (esc "This invitation is not available for new purchases. Please contact Okashi School if you need help.")
        , elAttr "p" [("class","invitation-note")] (esc (if isNothing (ilOriginalSlot value)
            then "Go straight to secure payment. Your transferable ticket lets you choose a class later. No account needed."
            else "Go straight to secure payment. Payment confirms your place for the selected class. Your ticket is transferable. No account needed."))
        , elAttr "a" [("href","/contact"),("rel","noreferrer")] (esc "Ask us a question")
        ]
  where
    amount = formatPrice (ilPrice value)
    primaryDate = case [choice | choice@(sid, _) <- ilDates value, Just sid == ilOriginalSlot value] of
      choice:_ -> Just choice
      [] -> Nothing
    otherDates = case (ilOriginalSlot value, primaryDate) of
      (Just original, Nothing) -> [choice | choice@(sid, _) <- ilDates value, sid /= original]
      _ -> []
    checkoutButton selected label = elAttr "form" [("method","post"),("action",ilCheckoutAction value)] $
      csrfField (ilCsrf value)
      <> elAttr "button" ([("type","submit"),("class","sww-buy")] <> maybe [] (\sid -> [("name","slot"),("value",sid),("aria-label",label <> maybe "" ((" — " <>) . ieWhen) (lookup sid (ilDates value)))]) selected) (esc label)
    dateCard (sid, event) = elAttr "article" [("class","invitation-date")] $
      el "h3" (esc (ieWhen event))
      <> elAttr "p" [("class","invitation-location")] (esc (ieWhere event))
      <> (if T.null (ieDescription event) then mempty else elAttr "p" [("class","invitation-description")] (esc (ieDescription event)))
      <> checkoutButton (Just sid) ("Book for " <> amount)

-- The index only contains admin paths. The private URL belongs to the
-- invitation detail, never to the search index or command palette.
invitationsPage :: Text -> [(Text,Text)] -> [InvitationRow] -> Maybe Text -> Html
invitationsPage = invitationsPageFor Nothing

invitationsPageFor :: Maybe InvitationForm -> Text -> [(Text,Text)] -> [InvitationRow] -> Maybe Text -> Html
invitationsPageFor draft csrf events rows message = adminDoc "Invitations" $ box "wrap ops" $ htmlConcat
  [ if isJust draft then maybe mempty (draftAlert "#new-invitation") message
      else maybe mempty (elAttr "p" [("class","flash error"), ("role","alert")] . esc) message
  , box "page-head" (el "h1" (esc "Invitations") <>
      elAttr "a" [("class","button primary"), ("href","#new-invitation")] (icon "plus" <> esc "New invitation"))
  , if null rows then note "Give a friend, venue or partner a reusable private link. Download a card to share or print."
    else box "ops-metrics" $
        linkedMetric "#invitations-enabled" "Enabled links" (count (length (filter irEnabled rows))) ("of " <> count (length rows) <> " invitations")
        <> linkedMetric "#invitations-paid" "Paid purchases" (count (sum (map irPurchases rows))) "All invitations"
        <> metric "Gross sales" (total irGross) "Before refunds"
        <> metric "Referral fees" (total irFee) "Accrued"
  , elAttr "details" ([("id","new-invitation"), ("class","card ops-panel"), ("data-ops-create","")]
      <> [("open","") | null rows || isJust draft]) $
      elAttr "summary" [("data-command","Create an invitation"), ("data-keywords","partner referral discount new link")] (esc "Create an invitation")
      <> elAttr "form" [("class","stack"), ("method","post"), ("action","/admin/invitations")] (htmlConcat
        [ csrfField csrf
        , el "label" (esc "Inviter’s name" <> voidElAttr "input"
            [("type","text"), ("id","invitation-name"), ("name","name"), ("value",ifName input), ("maxlength","100"), ("required",""), ("autocomplete","off")])
        , box "row" (amountField "ticket-price" "ticketPrice" "Total ticket price (£)" (ifTotal input) "70.00"
                 <> amountField "referral-fee" "referralFee" "Referral fee per ticket (£)" (ifFee input) "0")
        , elAttr "p" [("id","invitation-preview"), ("class","hint"), ("role","status")] (esc "The referral fee comes out of the total ticket price.")
        , box "row" $
            el "label" (esc "What can guests buy?" <>
              elAttr "select" [("id","invitation-scope"), ("name","scope")]
                (option "general" "Transferable ticket"
                <> elAttr "option" ([("value","event")] <> [("selected","") | dated]
                     <> [("disabled","") | null events && not dated]) (esc "Specific class")))
            <> el "label" (esc "Class" <>
              elAttr "select" [("id","invitation-slot"), ("name","slot")]
                (option "" "Choose a class" <> htmlConcat [elAttr "option" ([("value",value)] <>
                  [("selected","") | value == ifSlot input]) (esc label) | (value,label) <- classOptions]))
        , if null events then box "inline" (note "Guests choose a date later. No upcoming classes are scheduled."
            <> elAttr "a" [("href","/admin/bookings#create-class")] (esc "Schedule a class"))
          else note "A transferable ticket lets guests choose a date later. A specific class offers alternatives only when full."
        , box "actions" (elAttr "button" [("class","primary"), ("type","submit")] (esc "Create invitation")
            <> note "You’ll get a reusable link and two designs for sharing or printing.")
        ])
  , if null rows then mempty else elAttr "section" [("id","invitations"), ("class","card stack"), ("data-ops-list","")] $
      el "h2" (esc ("Your invitations · " <> count (length rows)))
      <> listTools "Find an invitation" "Inviter, class or price"
           [("","All invitations"), ("enabled","Enabled"), ("disabled","Disabled"), ("paid","With purchases")]
      <> box "ops-list" (htmlConcat (map invitation rows))
      <> feeNote
  ]
  where
    input = maybe (InvitationForm "" "" "0" "general" "") id draft
    -- A shared schedule may appear on multiple pages. Match the first
    -- definition of a class, as the invitation handler does.
    classOptions = M.toAscList (M.fromListWith (flip const) events)
    dated = ifScope input == "event"
    -- Decimal text fields can retain even a malformed amount for correction.
    amountField ident name label value example = el "label" (esc label <> voidElAttr "input"
      [("type","text"), ("inputmode","decimal"), ("id",ident), ("name",name), ("value",value)
      , ("pattern","[0-9]{1,6}([.][0-9]{1,2})?"), ("title","Enter pounds with up to two decimal places.")
      , ("placeholder",example), ("required",""), ("autocomplete","off")])
    total field = T.intercalate " + " [formatPrice (cents currency value) | (currency,value) <- M.toAscList amounts]
      where amounts = M.fromListWith (+) [(priceCurrency p, centsInt (priceAmount p)) | row <- rows, let p = field row]
    invitation row =
      let group = if irEnabled row then "enabled" else "disabled"
          title = box "ops-grow" (el "strong" (esc (irName row)) <> note (irScope row) <> note (irTier row))
       in elAttr "a" [("href",irDetailHref row), ("class","ops-invitation ops-line")
                    , ("data-status",group <> if irPurchases row > 0 then " paid" else "")
                    , ("data-search", T.unwords [irName row, irScope row, irTier row])] $
          title <> status (irEnabled row) <> box "ops-totals"
            (tally "Paid" (count (irPurchases row)) <> tally "Gross" (formatPrice (irGross row)) <> tally "Fees" (formatPrice (irFee row)))
          <> icon "arrow-right"

invitationDetailPage :: InvitationDetail -> Maybe Text -> Html
invitationDetailPage value message = adminDoc "Invitation details" $ box "wrap ops" $ htmlConcat
  [ box "inline" (elAttr "a" [("href","/admin/invitations")] (esc "← Invitations"))
  , maybe mempty (elAttr "p" [("class","flash error"), ("role","alert")] . esc) message
  , box "page-head" (el "h1" (esc (idName value)) <> status enabled)
  , box "ops-metrics" $
      metric "Paid purchases" (count (idPurchases value)) "All time"
      <> metric "Gross sales" (formatPrice (idGross value)) "Before refunds"
      <> metric "Referral fees" (formatPrice (idFee value)) "Accrued"
  , box "card stack" $
      box "page-head" (el "h2" (esc (idTier value)) <>
        elAttr "a" [("class","ops-external"), ("href",idShareUrl value), ("rel","noreferrer"), ("target","_blank")]
          (esc "Open invitation" <> icon "arrow-up-right"))
      <> el "p" (esc (idScope value))
      <> (if enabled then note "Anyone with this private link can use it for more than one purchase."
          else box "ops-notice" (icon "alert" <> esc "New purchases are disabled. Previously purchased tickets stay valid."))
      <> copyField "invitation-link" "Private invitation link" (idShareUrl value)
  , box "ops-cards" $
      card "For sharing with friends" ("“Okashi School and " <> idName value <> " invite you to a mochi-making class.”")
        "Shared card" (idPdfUrl value) (idPngUrl value)
      <> card ("Addressed to " <> idName value) ("“Dear " <> idName value <> ", you are invited to a mochi-making class.”")
        "Personal card" (idPersonalPdfUrl value) (idPersonalPngUrl value)
  , elAttr "section" [("id","sales"), ("class","card stack"), ("data-ops-list","")] $
      el "h2" (esc "Sales from this invitation")
      <> (if null (idSales value) then note "No paid purchases yet." else
          listTools "Find a purchase" "Ticket, payment reference or date" []
          <> box "ops-list" (htmlConcat (map sale (sortOn (Down . isrPurchasedAt) (idSales value)))) <> feeNote)
  , box "card stack" (el "h2" (esc "Invitation access")
      <> elAttr "form" ([("class","ops-line"), ("method","post"), ("action",idDisableAction value)] <>
          [("data-confirm","Disable the invitation from " <> idName value <> "? This stops new purchases. Existing tickets stay valid.") | enabled]) (
          csrfField (idCsrf value)
          <> voidElAttr "input" [("type","hidden"), ("name","enabled"), ("value",if enabled then "no" else "yes")]
          <> box "ops-grow" (note (if enabled then "Disabling stops new purchases. Existing tickets stay valid."
                                  else "Enabling lets anyone with the same link or printed card buy again."))
          <> elAttr "button" [("type","submit"), ("class",if enabled then "danger" else "primary")]
               (esc (if enabled then "Disable invitation" else "Enable invitation")))
      <> (if enabled || idPurchases value > 0 then mempty else
          elAttr "form" [("class","ops-line"), ("method","post"), ("action",idDeleteAction value)
            , ("data-confirm","Permanently delete the invitation from " <> idName value <> "? Its link and printed cards will stop working. This cannot be undone.")] (
              csrfField (idCsrf value)
              <> box "ops-grow" (note "Only unused invitations can be deleted. Invitations with checkout or purchase history are kept for your records.")
              <> elAttr "button" [("type","submit"), ("class","danger")] (esc "Delete unused invitation permanently"))))
  ]
  where
    enabled = idEnabled value
    card title copy variant pdf png = box "card stack" (el "h2" (esc title) <> note copy <>
      box "actions" (download variant pdf "PDF" <> download variant png "PNG"))
    download variant url format = elAttr "a" [("href",url), ("class","button"), ("download","")] $
      icon "download" <> esc (variant <> " " <> format)
    sale row = elAttr "article" [("class","ops-line"), ("data-status","")
                   , ("data-search",T.unwords [isrCode row,isrPaymentReference row,isrPurchasedAt row,timestamp (isrPurchasedAt row)])] $
      box "ops-grow" (el "strong" (esc (isrStatus row)) <> note (timestamp (isrPurchasedAt row))
        <> copyCode "ticket code" (isrCode row) <> copyCode "payment reference" (isrPaymentReference row))
      <> box "ops-totals" (tally "Price" (formatPrice (isrPrice row)) <> tally "Referral fee" (formatPrice (isrFee row)))

box :: Text -> Html -> Html
box cls = elAttr "div" [("class", cls)]

count :: Int -> Text
count = T.pack . show

note :: Text -> Html
note = elAttr "p" [("class","hint")] . esc

tally :: Text -> Text -> Html
tally label amount = box "ops-tally" (el "small" (esc label) <> el "strong" (esc amount))

status :: Bool -> Html
status enabled = elAttr "span" [("class", if enabled then "pill on" else "pill off")]
  (esc (if enabled then "Enabled" else "Disabled"))

feeNote :: Html
feeNote = note "Referral fees accrue before refunds or settlements. This report records amounts owed. Payouts are handled separately."

privateDoc :: Text -> Text -> Html -> Html
privateDoc title css body = rawHtml "<!DOCTYPE html>" <> elAttr "html" [("lang","en")] (
  el "head" (htmlConcat
    [ voidElAttr "meta" [("charset","utf-8")]
    , voidElAttr "meta" [("name","viewport"),("content","width=device-width, initial-scale=1")]
    , voidElAttr "meta" [("name","robots"),("content","noindex, nofollow, noarchive")]
    , voidElAttr "meta" [("name","referrer"),("content","no-referrer")]
    , el "title" (esc title)
    , el "style" (rawHtml css)
    ]) <> el "body" body)

landingCss :: Text
landingCss = brandFontFaces <> T.unlines
  [ ".invitation{max-width:680px;margin:0 auto;padding:36px 20px;min-height:100vh;display:grid;align-items:center}"
  , ".invitation a{color:var(--sww-accent)}"
  , ".invitation-card{text-align:center;border:1px solid var(--sww-accent);padding:44px 32px;background:var(--sww-bg);overflow-wrap:anywhere}"
  , ".invitation-brand{font:600 clamp(34px,6vw,48px)/1.1 var(--sww-mast);color:var(--sww-fg);text-decoration:none}"
  , ".invitation h1{font:600 clamp(30px,5vw,42px)/1.15 var(--sww-display);margin:8px 0 24px}"
  , ".invitation-intro{font-size:18px;line-height:1.5;margin:0 0 20px}"
  , ".invitation-event{font-weight:600}.invitation-price{font-size:22px;font-weight:600;margin:22px 0}"
  , ".invitation-location{line-height:1.5;margin:10px 0}.invitation-description{font-size:15px;line-height:1.6;margin:18px 0}"
  , ".invitation .sww-buy{width:100%;font-size:16px;min-height:48px;padding:13px 16px}"
  , ".invitation .sww-buy:focus-visible{outline:3px solid var(--sww-fg);outline-offset:3px}.invitation .sww-buy:hover{filter:brightness(.93)}"
  , ".invitation-dates,.invitation-gift{margin-top:30px}.invitation h2{font:600 25px/1.25 var(--sww-display);margin:0 0 18px}"
  , ".invitation-date{border-top:1px solid var(--sww-border);padding:20px 0 4px;margin-top:16px;text-align:left}.invitation-date h3{font:600 18px/1.5 var(--sww-body);margin:0}.invitation-date .invitation-location{font-size:15px;margin:6px 0 14px}.invitation-date .invitation-description{margin:8px 0 16px}.invitation-gift p{line-height:1.5}"
  , ".invitation-note{font-size:14px;line-height:1.6;margin:24px 0}.invitation-message{border:1px solid var(--sww-border);padding:12px}"
  , "@media(max-width:440px){.invitation{padding:18px 14px}.invitation-card{padding:30px 20px}}"
  ]

csrfField :: Text -> Html
csrfField value = voidElAttr "input" [("type","hidden"),("name","csrf"),("value",value)]

option :: Text -> Text -> Html
option value = elAttr "option" [("value",value)] . esc
