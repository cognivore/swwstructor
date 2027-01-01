{-# LANGUAGE OverloadedStrings #-}

-- | The constructor's admin: a content editor, not a settings page. The owner
-- writes content — pages, sections, headlines, stories, products, theme — and
-- the sticky/wm engine places it; the owner never touches layout. This module
-- renders the editor (dashboard, page editor with a live split preview, a form
-- per section kind with add/remove for list items, a theme editor, and the
-- Stripe-keys tab) and provides the PURE parsers that turn a submitted form back
-- into a 'SectionSpec' / 'Theme'. The server ("Swwstructor.Server.App") is a
-- thin shell that wires these to the edit operations in "Swwstructor.Edit".
module Swwstructor.Server.Admin
  ( -- * Pages
    adminLoginPage
  , adminDoc
  , editorDoc
  , icon
  , commandIndex
  , loadOverview
  , sectionSummary
  , dashboardPage
  , pageEditorPage
  , sectionFormPage
  , themeEditorPage
  , stripePage
  , bookingsPage
  , ClassDraft(..), emptyClassDraft, parseClassDraft
  , venuesPage
  , templatePage
  , mediaLibraryPage
    -- * Pure form parsers
  , parseSection
  , parseTheme
  , appendGeneratedSlots
  , sectionFields
  ) where

import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import Swwstructor.Block (AreaFilter (..), BuyTarget (BuyTarget), NavLink (NavLink), navHref, navLabel)
import Swwstructor.Content
  ( Availability (..)
  , Cta (Cta)
  , HeroContent (..)
  , ImageRef (..)
  , PageSpec (pagePath, pageTitle)
  , Partial (partialName, partialSections)
  , Product (..)
  , SectionSpec (..)
  , SiteSpec (sitePartials, sitePages, siteTheme)
  , SlotSpec (..)
  , Story (..)
  , imageRef
  , redeemPath
  , scheduleClass
  )
import Swwstructor.Server.Admin.Shell
import Swwstructor.Server.Admin.Overview (sectionSummary, dashboardPage, commandIndex, loadOverview)
import Swwstructor.Server.Media (MediaEntry (..))
import Swwstructor.Edit
  ( generateSlots, isPartialPath, sectionKinds, sectionLabelOf, sectionTagOf
  , sectionsOf, partialNames, partialPath, partialPathName, containerTitle
  , blankSection, blankStory, blankProduct, blankSlot, matchingSections, canRemovePartial )
import Swwstructor.Server.Revisions
import Swwstructor.Templates (dependentPages, dependentPartials, wouldCreateCycle)
import Swwstructor.Html (Html, el, elAttr, esc, htmlConcat, voidElAttr)
import Swwstructor.Money
  ( Cents (Cents)
  , Currency (EUR, GBP, JPY, USD)
  , Price (Price)
  , centsInt
  , currencyCode
  , currencyOfCode
  , priceCurrency
  )
import Swwstructor.Server.Admin.Operations (ClassDraft (..), bookingsPage, emptyClassDraft, parseClassDraft, stripePage, venuesPage)
import Swwstructor.Theme
  ( Color (Color)
  , Density (Airy, Compact, Cozy)
  , Theme (..)
  , densityTag
  )

-- ---------------------------------------------------------------------------

-- | Page outline. A click on an included block goes straight to its source.
-- Only explicit actions mutate the site. The section picker opens a draft.
pageEditorPage :: SiteSpec -> Text -> Maybe Text -> Html
pageEditorPage site path message =
  editorDoc (if shared then "Shared blocks" else "Pages") $
    elAttr "div" [("class","wrap studio-workspace")] $
      flash message
      <> breadcrumbs (if shared then "/admin/template" else "/admin#pages")
           (if shared then "Shared blocks" else "Pages") title
      <> elAttr "div" [("class","edit-grid")] (
           elAttr "div" [("class","stack edit-sidebar")] (
                (if shared then usedOn site (fromMaybe "" (partialPathName path)) else titleCard)
             <> sectionsCard <> addCard)
           <> previewPane path)
  where
    shared = isPartialPath path
    title = fromMaybe (containerTitle path site) (partialPathName path)
    sectionList = sectionsOf path site
    guardFields = hidden "path" path <> hidden "revision" (containerRevision site path)
    titleCard = elAttr "details" [("class","card edit-title"),("id","page-title")] (
      el "summary" (icon "pages" <> el "span" (esc path) <> el "span" (esc "Edit title"))
      <> elAttr "form" [("method","post"),("action","/admin/page/title"),("data-editor","title")] (
         hidden "path" path <> hidden "revision" (pageTitleRevision path title)
         <> ipt "text" "title" "Page title" title
         <> editActions "Save title"))
    sectionsCard = elAttr "section" [("class","card outline")] (
      elAttr "header" [("class","page-head")] (
        el "h2" (esc "Sections" <> countLabel (length sectionList))
        <> elAttr "a" [("href","#add-section"),("class","button primary"),("data-command","Add a section")]
             (icon "plus" <> esc "Add section"))
      <> if null sectionList
           then elAttr "p" [("class","muted")] (esc "Choose your first section below, or bring in a shared block.")
           else htmlConcat (zipWith sectionRow [0..] sectionList))
    sectionRow i sec =
      let label = case sec of IncludePartial{} -> "Shared block"; _ -> shortKind sec
          summary = case sec of IncludePartial nm -> nm; _ -> sectionSummary sec
          target = case sec of
            IncludePartial nm | nm `elem` partialNames site -> pageUrl (partialPath nm)
            _ -> sectionUrl path i
          byIndex = guardFields <> hidden "i" (num i)
          move d glyph' hint = elAttr "form" [("method","post"),("action","/admin/section/move")] (
            byIndex <> hidden "d" (num d)
            <> elAttr "button" ([("class","quiet"),("type","submit"),("aria-label",hint <> " · " <> label <> " " <> num (i+1)),("title",hint)]
                <> [("disabled","") | i+d<0 || i+d>=length sectionList]) (esc glyph'))
       in elAttr "article" [("class","outline-row"),("data-index",num i)] (
          elAttr "a" [("href",target),("class","outline-link")] (
            elAttr "span" [("class","outline-index")] (case sec of IncludePartial{} -> icon "blocks"; _ -> esc (num (i+1)))
            <> el "span" (el "strong" (esc label) <> elAttr "span" [("class","muted")] (esc (T.take 92 summary))))
          <> elAttr "div" [("class","order-buttons")] (move (-1) "↑" "Move up" <> move 1 "↓" "Move down")
          <> elAttr "details" [("class","row-options")] (
             elAttr "summary" [("aria-label","Options for " <> label <> " " <> num (i+1))] (icon "more")
             <> elAttr "div" [("class","outline-tools")] (
               (case sec of
                 IncludePartial{} -> elAttr "a" [("href",sectionUrl path i)] (esc "Change linked block")
                 _ -> shareForm site path i sec)
               <> elAttr "form" [("method","post"),("action","/admin/section/delete")
                    ,("data-confirm","Remove this section from “" <> title <> "”? A copy will remain in version history.")] (
                  byIndex <> elAttr "button" [("type","submit"),("class","danger")]
                   (icon "trash" <> esc (case sec of IncludePartial{} -> "Remove from here"; _ -> "Delete section"))))))
    addCard = elAttr "section" [("class","card edit-picker"),("id","add-section")] (
        el "h2" (esc "Add a section")
        <> (case availableBlocks site path of
             [] -> mempty
             names@(first:_) -> elAttr "form" [("method","post"),("action","/admin/partial/place")] (
               guardFields <> selField "name" "Link an existing block" [(n,n) | n <- names] first
               <> elAttr "button" [("type","submit"),("data-command","Insert a shared block")] (icon "blocks" <> esc "Insert shared block")))
        <> htmlConcat [elAttr "details" ([("class","section-group")] <> [("open","") | group == "Writing"]) (
             el "summary" (esc group) <> elAttr "div" [("class","section-choices")] (
              htmlConcat [elAttr "a" [("href","/admin/section?path=" <> component path <> "&new=" <> kind)
                         ,("data-command","Add " <> shortKind item),("data-keywords",name)] (
                 icon (groupIcon group) <> esc (shortKind item))
                | kind <- kinds, Just item <- [blankSection kind], Just name <- [lookup kind sectionKinds]]))
              | (group,kinds) <- groups])
    groups =
      [("Writing",["prose","hero","richColumns","featureSplit","storyRow","gallery","ctaBand","contact"])
      ,("Shop and classes",["upcomingClasses","stripeCatalog","productGrid","scheduleClass"])
      ,("Navigation and branding",["compactMasthead","masthead","navStrip","ribbon","footer"])]
    groupIcon "Shop and classes" = "stripe"
    groupIcon "Writing" = "edit"
    groupIcon _ = "pages"

availableBlocks :: SiteSpec -> Text -> [Text]
availableBlocks site path =
  [n | n <- partialNames site, n `notElem` ["header","footer"],
   maybe True (\parent -> not (wouldCreateCycle site parent n)) (partialPathName path)]

num :: Int -> Text
num = T.pack . show

countLabel :: Int -> Html
countLabel = elAttr "span" [("class","edit-count")] . esc . num

shortKind :: SectionSpec -> Text
shortKind sec = case sec of
  ProseSection{} -> "Text"
  RichColumns{} -> "Text columns"
  FeatureSplit{} -> "Feature and sidebar"
  CtaBand{} -> "Call to action"
  ScheduleClass{} -> "Redeem a ticket"
  IncludePartial{} -> "Shared block"
  _ -> T.strip (T.takeWhile (/='(') (sectionLabelOf sec))

breadcrumbs :: Text -> Text -> Text -> Html
breadcrumbs parent label title =
  elAttr "header" [("class","edit-heading")] (
    elAttr "a" [("href",parent)] (esc label)
    <> elAttr "span" [("aria-hidden","true")] (esc "/")
    <> el "h1" (esc title))

usedOn :: SiteSpec -> Text -> Html
usedOn site name =
  elAttr "div" [("class","used-on")] (
    el "strong" (esc (if null pages then "Not on a page yet" else "Used on"))
    <> htmlConcat [elAttr "a" [("href",pageUrl (pagePath pg))] (esc (pageTitle pg)) | pg <- pages]
    <> htmlConcat [elAttr "a" [("href",pageUrl (partialPath (partialName p)))] (icon "blocks" <> esc (partialName p)) | p <- nested])
  where pages = dependentPages site name
        nested = dependentPartials site name

shareForm :: SiteSpec -> Text -> Int -> SectionSpec -> Html
shareForm site path index sec =
  elAttr "form" [("method","post"),("action","/admin/partial/share"),("class","share-block")] (
    hidden "path" path <> hidden "i" (num index) <> hidden "revision" (siteRevision site)
    <> el "strong" (icon "blocks" <> esc "Make reusable")
    <> elAttr "p" [("class","hint")] (esc "Keep one original. Editing it updates every linked page.")
    <> elAttr "label" [("class","field")] (el "span" (esc "Block name") <> voidElAttr "input"
      [("type","text"),("name","name"),("required",""),("maxlength","80"),("placeholder","e.g. Upcoming workshops")])
    <> (if length matches < 2 then mempty else
          chk "all" ("Link all " <> num (length matches) <> " identical copies") False
          <> elAttr "p" [("class","hint")] (esc (T.intercalate " · " [containerTitle p site | (p,_) <- matches])))
    <> elAttr "button" [("type","submit"),("class","primary")] (esc "Create shared block"))
  where matches = matchingSections site sec

templatePage :: SiteSpec -> Maybe Text -> Html
templatePage site message =
  editorDoc "Shared blocks" $ elAttr "div" [("class","wrap shared-library")] (
    flash message
    <> elAttr "header" [("class","page-head")] (
       el "div" (el "h1" (esc "Shared blocks")
            <> elAttr "p" [("class","muted")] (esc "Edit once to update every linked page. Header and footer appear on all pages."))
       <> elAttr "a" [("href","#new-block"),("class","button primary"),("data-command","Create a shared block")] (icon "plus" <> esc "New block"))
    <> htmlConcat (map partialRow (sitePartials site))
    <> elAttr "form" [("method","post"),("id","new-block"),("class","card"),("action","/admin/partial/new")] (
          el "h2" (esc "New shared block")
          <> elAttr "div" [("class","inline")] (ipt "text" "name" "Block name" ""
             <> elAttr "button" [("type","submit"),("class","primary")] (esc "Create block")))
    <> elAttr "p" [("class","muted")] (
          esc "Already written it? Open a page and choose Make reusable from a section’s options. You can link all identical copies in one step."))
  where
    partialRow p =
      let name = partialName p
          path = partialPath name
          auto = name `elem` ["header","footer"]
          content = partialSections p
       in elAttr "article" [("class","card shared-row")] (
         elAttr "div" [("class","page-head")] (
           elAttr "a" [("href",pageUrl path)] (icon "blocks" <> el "h2" (esc name) <> countLabel (length content))
           <> elAttr "div" [("class","inline")] (
             (if canRemovePartial site name then
              elAttr "form" [("method","post"),("action","/admin/partial/delete"),("data-confirm","Delete the unused block “" <> name <> "”?")] (
                 hidden "name" name <> hidden "revision" (containerRevision site path) <> btn "danger" "delete" "Delete")
              else mempty)
             <> elAttr "a" [("class","button"),("href",pageUrl path)] (icon "edit" <> esc "Edit block")))
         <> htmlConcat [elAttr "a" [("class","shared-section"),("href",sectionUrl path i)] (
              el "strong" (esc (shortKind section)) <> el "span" (esc (T.take 110 (sectionSummary section))) <> icon "arrow-right")
             | (i,section) <- zip [0..] content]
         <> usedOn site name
         <> if auto || null (sitePages site) then mempty else
           elAttr "details" [("class","share-place")] (
            el "summary" (esc "Add to a page")
            <> elAttr "form" [("method","post"),("action","/admin/partial/place"),("class","inline")] (
              hidden "name" name <> hidden "siteRevision" (siteRevision site)
              <> selField "path" "Destination" [(pagePath pg,pageTitle pg) | pg <- sitePages site] "/"
              <> elAttr "button" [("type","submit")] (esc "Link block"))))

-- | Make a new section without publishing placeholder content.
sectionFormPage :: SiteSpec -> Text -> Int -> Maybe Text -> SectionSpec -> Maybe Text -> Html
sectionFormPage site path i kind sec message =
  editorDoc (shortKind sec) $ elAttr "div" [("class","wrap studio-workspace")] (
    flash message
    <> breadcrumbs (pageUrl path) (fromMaybe (containerTitle path site) (partialPathName path))
       ((if kind == Nothing then "" else "Add ") <> shortKind sec)
    <> elAttr "div" [("class","edit-grid")] (
         elAttr "div" [("class","edit-sidebar stack")] (
           maybe mempty (usedOn site) (partialPathName path)
           <> elAttr "form" [("method","post"),("action",url),("class","card edit-fields")
                         ,("data-editor","section"),("data-path",path),("data-index",num i)
                         ,("data-page-width",num (themeMaxWidth (siteTheme site)))] (
               hidden "revision" rev <> hidden "type" (sectionTagOf sec)
               <> sectionFields (availableBlocks site path) sec
               <> editActions (if kind == Nothing then "Publish changes" else "Publish section"))
           <> (case (kind,sec) of
                (Nothing,IncludePartial name) -> elAttr "a" [("class","button"),("href",pageUrl (partialPath name))] (esc "Edit original block")
                (Nothing,_) -> elAttr "details" [("class","card edit-reuse")] (
                  elAttr "summary" [("data-command","Make this section reusable")] (icon "blocks" <> esc "Make reusable")
                  <> elAttr "p" [("class","hint")] (esc "This links the published version. Publish any pending changes first.")
                  <> shareForm site path i sec)
                _ -> mempty))
         <> previewPane path))
  where
    url = maybe (sectionUrl path i) (\k -> "/admin/section?path=" <> component path <> "&new=" <> component k) kind
    rev = maybe (sectionRevision path i sec) (newSectionRevision site path) kind

editActions :: Text -> Html
editActions label = elAttr "div" [("class","actions edit-actions")] (
    elAttr "span" [("role","status"),("class","save-status")] (esc "Draft")
    <> elAttr "button" [("class","primary"),("type","submit"),("name","action"),("value","save"),("data-command",label)]
        (icon "check" <> esc label))

previewPane :: Text -> Html
previewPane path =
  elAttr "aside" [("class","preview"),("aria-label","Site preview")] (
    elAttr "header" [("class","preview-toolbar")] (
       el "strong" (esc "Preview")
       <> elAttr "div" [("class","preview-sizes"),("hidden","")] (
          htmlConcat [elAttr "button" [("type","button"),("data-width",w),("aria-pressed",if w=="0" then "true" else "false")
                     ,("data-command","Preview · " <> label)] (esc label) | (w,label) <- [("0","Fit"),("390","Phone"),("1280","Desktop")]])
       <> elAttr "button" [("type","button"),("class","quiet"),("data-expand",""),("aria-label","Expand preview"),("hidden","")] (icon "arrow-up-right"))
    <> elAttr "div" [("class","preview-frame")] (
         elAttr "iframe" [("src","/admin/render?path=" <> component path),("title","Website preview")
                         ,("sandbox","allow-same-origin"),("referrerpolicy","no-referrer")] mempty)
    <> elAttr "p" [("class","hint"),("role","status")] (esc "Select a section in the preview to edit it."))


sectionFields :: [Text] -> SectionSpec -> Html
sectionFields partials s = case s of
  Masthead t tag ->
    ipt "text" "title" "Wordmark / title" t <> ipt "text" "tagline" "Tagline (optional)" (orEmpty tag)
  CompactMasthead t tag ->
    ipt "text" "title" "Wordmark / title" t <> ipt "text" "tagline" "Tagline (optional)" (orEmpty tag)
  NavStrip ls sticky ->
    chk "sticky" "Pin to top for the whole page (always sticky)" sticky <> linkList "links" ls
  Ribbon ls -> linkList "links" ls
  Hero h ->
    ipt "text" "kicker" "Kicker (optional)" (orEmpty (heroKicker h))
      <> ipt "text" "headline" "Headline" (heroHeadline h)
      <> txtArea "dek" "Introduction" (orEmpty (heroDek h))
      <> txtArea "body" "Body" (orEmpty (heroBody h))
      <> imgFields "img" (heroImage h)
      <> ctaFields "cta" (heroCta h)
  FeatureSplit rho gut m r ->
    elAttr "div" [("class", "row")] (ipt "number" "rho" "Main column ratio (0-1)" (numT rho) <> ipt "number" "gutter" "Gutter (px)" (numT gut))
      <> el "h2" (esc "Main column stories")
      <> storyList "main" m
      <> el "h2" (esc "Rail stories")
      <> storyList "rail" r
  StoryRow ss -> storyList "stories" ss
  ProductGrid t intro ps ->
    ipt "text" "title" "Title (optional)" (orEmpty t)
      <> txtArea "intro" "Intro (optional)" (orEmpty intro)
      <> el "h2" (esc "Products")
      <> productList "products" ps
  StripeCatalog t intro ->
    elAttr "p" [("class", "muted")] (esc "This section shows your LIVE Stripe catalogue \x2014 names, prices and photos come straight from Stripe and refresh automatically. To change the products, edit them at dashboard.stripe.com \x2192 Product catalogue; there is nothing to maintain here.")
      <> ipt "text" "title" "Title above the grid (optional)" (orEmpty t)
      <> txtArea "intro" "Intro line (optional)" (orEmpty intro)
  ScheduleClass t intro maxWeekly slots _ ->
    elAttr "p" [("class", "muted")] (esc "Students who bought a class cash their ticket in here: they pick a class card, enter their ticket code and the name they'd like to be called, and the class lands on the staff calendar. They get a booking page with a calendar file to save. Classes that fill up (or are claimed whole by a private ticket) disappear by themselves.")
      <> elAttr "p" [("class", "hint")] (
        esc "This form also has a page of its own at "
          <> elAttr "a" [("href", redeemPath), ("target", "_blank")] (esc redeemPath)
          <> esc " \x2014 hidden from the menu, for QR codes and printed links. Each card shows the venue's compass point, the class title and the address; what you change here shows there too.")
      <> ipt "text" "title" "Title (optional)" (orEmpty t)
      <> txtArea "intro" "Intro (optional)" (orEmpty intro)
      <> ipt "number" "maxWeekly" "Most classes you'll teach in one week (0 = no limit)" (T.pack (show maxWeekly))
      <> elAttr "p" [("class", "hint")] (esc "Once that many classes in a week have at least one booking, the week's remaining empty times disappear \x2014 students can still join the classes already scheduled.")
      <> availabilityBuilder
      <> elAttr "h2" [("style", "margin-top:18px")] (esc ("Classes on offer (" <> T.pack (show (length slots)) <> ")"))
      <> slotList "slots" slots
  UpcomingClasses t intro priceIds filters _ ->
    elAttr "p" [("class", "muted")] (esc "Shows the upcoming dates from your Schedule a class section, with live availability and prices. Students choose a date and pay to confirm their place. Edit dates in the schedule; edit ticket prices in Stripe.")
      <> ipt "text" "title" "Title (optional)" (orEmpty t)
      <> txtArea "intro" "Intro (optional)" (orEmpty intro)
      <> txtArea "priceIds" "Stripe price IDs offered for these classes (one per line)" (T.intercalate "\n" priceIds)
      <> txtArea "areaFilters" "Venue filter buttons (optional, one per line: Label = class area)" (T.intercalate "\n" [afLabel f <> " = " <> afArea f | f <- filters])
      <> elAttr "p" [("class", "hint")] (esc "For example \x201C\&East: JUJUHOME = JUJUHOME, Hackney Wick\x201D. The area must match a class's area exactly. The buttons appear under the dates once at least two of them have classes on offer.")
  RichColumns t cs ->
    ipt "text" "title" "Title (optional)" (orEmpty t) <> el "h2" (esc "Columns") <> textList "columns" cs
  Gallery t imgs ->
    ipt "text" "title" "Title (optional)" (orEmpty t) <> el "h2" (esc "Images") <> imageList "images" imgs
  CtaBand h b cta ->
    ipt "text" "headline" "Headline" h <> txtArea "body" "Body (optional)" (orEmpty b) <> ctaFields "cta" cta
  Contact t b email ->
    ipt "text" "title" "Title" t
      <> txtArea "body" "Body (optional)" (orEmpty b)
      <> ipt "text" "email" "Email (optional)" (orEmpty email)
      <> elAttr "p" [("class", "hint")] (esc "The address is never printed on the page \x2014 visitors see a \x201CShow email address\x201D button and get it only after an automatic spam-protection check (proof-of-work).")
  ProseSection k h b ->
    ipt "text" "kicker" "Kicker (optional)" (orEmpty k) <> ipt "text" "headline" "Heading (optional)" (orEmpty h) <> txtArea "body" "Body" b
  FooterBand t -> txtArea "text" "Footer text" t
  IncludePartial nm ->
    if null partials
      then elAttr "p" [("class", "muted")] (esc "No blocks available. Create a shared block first.")
      else
        elAttr "p" [("class", "muted")] (esc "Changes to the original will appear here automatically.")
          <> selField "partial" "Link to block" [(p, p) | p <- partials] nm

-- nested editors --------------------------------------------------------------

storyList :: Text -> [Story] -> Html
storyList ln = formList ln "story" blankStory (storyFields ln)

-- The template stays inert, so a no-JS post still contains exactly the
-- visible rows. The client assigns stable draft identities independent of
-- the positional names accepted by the server.
formList :: Text -> Text -> a -> (Int -> a -> Html) -> [a] -> Html
formList name label blank render rows =
  elAttr "div" [("class","form-list"),("data-list",name),("data-label",label)] (
    hidden (name <> "-count") (num (length rows))
    <> el "template" (row 0 blank)
    <> elAttr "div" [("class","list-rows")] (htmlConcat (zipWith row [0..] rows))
    <> btn "ghost" ("add-" <> name) ("+ Add " <> label))
  where row i item = elAttr "div" [("class","list-item")] (render i item)

storyFields :: Text -> Int -> Story -> Html
storyFields ln i s =
  fieldset' ("Story " <> T.pack (show (i + 1))) $
    ipt "text" (ix ln i "kicker") "Kicker" (orEmpty (storyKicker s))
      <> ipt "text" (ix ln i "headline") "Headline" (storyHeadline s)
      <> ipt "text" (ix ln i "href") "Link (href)" (orEmpty (storyHref s))
      <> txtArea (ix ln i "dek") "Standfirst / dek" (orEmpty (storyDek s))
      <> elAttr "div" [("class", "row")] (ipt "text" (ix ln i "byline") "Byline" (orEmpty (storyByline s)) <> ipt "text" (ix ln i "timestamp") "Timestamp" (orEmpty (storyTimestamp s)))
      <> txtArea (ix ln i "body") "Body" (orEmpty (storyBody s))
      <> imgFields (ln <> "-" <> T.pack (show i) <> "-img") (storyImage s)
      <> chk (ix ln i "sticky") "Pin the image while this story is read (sticky)" (storyImageSticky s)
      <> btn "danger" ("del-" <> ln <> "-" <> T.pack (show i)) "Remove story"

productList :: Text -> [Product] -> Html
productList ln = formList ln "product" (blankProduct 0) (productFields ln)

productFields :: Text -> Int -> Product -> Html
productFields ln i p =
  let (amt, cur) = priceToInput (prodPrice p)
      BuyTarget tgt = prodBuy p
   in fieldset' ("Product " <> T.pack (show (i + 1))) $
        ipt "text" (ix ln i "name") "Name" (prodName p)
          <> txtArea (ix ln i "blurb") "Blurb" (prodBlurb p)
          <> elAttr "div" [("class", "row")] (ipt "text" (ix ln i "price") "Price (e.g. 85 or 12.50)" amt <> selField (ix ln i "currency") "Currency" currencyOptions cur)
          <> ipt "text" (ix ln i "buy") "Buy id (unique, for checkout)" tgt
          <> chk (ix ln i "onsale") "On sale (untick to show it greyed out, not buyable)" (prodAvailability p == OnSale)
          <> imgFields (ln <> "-" <> T.pack (show i) <> "-img") (prodImage p)
          <> btn "danger" ("del-" <> ln <> "-" <> T.pack (show i)) "Remove product"

-- | The availability plan: a date range, teaching days, up to two time
-- windows (afternoon / evening), an area and a capacity — one submit
-- generates all the matching slots below. The okashi rhythm (class, 2h
-- break, class) is the pre-filled default.
availabilityBuilder :: Html
availabilityBuilder =
  elAttr "details" [("class","availability")] $ el "summary" (esc "Add a range of classes") <>
    elAttr "p" [("class", "hint")] (esc "Pick the dates, tick the days you teach, and set the two daily time windows (leave a window blank to skip it). Generated classes appear in the list below \x2014 remove any you don't want, then Save.")
      <> elAttr "div" [("class", "row")] (
           ipt "date" "gen-from" "From" ""
             <> ipt "date" "gen-to" "To" ""
         )
      <> elAttr "div" [("class", "inline"), ("style", "gap:14px;flex-wrap:wrap;margin:10px 0 2px")] (
           htmlConcat
             [ elAttr "label" [("class", "inline")] (
                 voidElAttr "input" ([("type", "checkbox"), ("name", "gen-day-" <> T.pack (show j)), ("value", "on")] <> [("checked", "checked") | j < (5 :: Int)])
                   <> el "span" (esc d)
               )
             | (j, d) <- zip [0 :: Int ..] ["Mon", "Tue", "Wed", "Thu", "Fri", "Sat", "Sun"]
             ]
         )
      <> elAttr "div" [("class", "row")] (
           ipt "text" "gen-aft-start" "Afternoon class starts" "14:00"
             <> ipt "text" "gen-aft-end" "\x2026 ends" "16:00"
             <> ipt "text" "gen-eve-start" "Evening class starts" "18:00"
             <> ipt "text" "gen-eve-end" "\x2026 ends" "20:00"
         )
      <> elAttr "div" [("class", "row")] (
           ipt "text" "gen-area" "Area (e.g. Islington / Finsbury Park)" ""
             <> ipt "number" "gen-cap" "Places per class" "6"
         )
      <> elAttr "div" [("class", "actions")] (btn "primary" "gen-slots" "Add these classes")

slotList :: Text -> [SlotSpec] -> Html
slotList ln = formList ln "class" blankSlot {slotDate = "", slotArea = ""} (slotFields ln)

slotFields :: Text -> Int -> SlotSpec -> Html
slotFields ln i s =
  elAttr "div" [("class", "sec"), ("style", "align-items:flex-end;gap:8px")] $
    elAttr "div" [("style", "flex:1")] (
      elAttr "div" [("class", "row")] (
        ipt "date" (ix ln i "date") "Date" (slotDate s)
          <> ipt "time" (ix ln i "start") "Starts" (slotStart s)
          <> ipt "time" (ix ln i "end") "Ends" (slotEnd s)
          <> ipt "text" (ix ln i "area") "Area" (slotArea s)
          <> ipt "number" (ix ln i "cap") "Places" (T.pack (show (slotCap s)))
      )
        <> ipt "text" (ix ln i "description") "What this class is (optional, shown on its card \x2014 **bold** and [links](https://\x2026) work)" (slotDescription s)
    )
      <> removeItem ln i

textList :: Text -> [Text] -> Html
textList ln = formList ln "column" "" $ \j c ->
  fieldset' ("Column " <> num (j + 1)) (txtArea (ix ln j "text") "Text" c <> removeItem ln j)

imageList :: Text -> [ImageRef] -> Html
imageList ln = formList ln "image" (imageRef "") $ \j img ->
  fieldset' ("Image " <> num (j + 1)) (imgInner (ix ln j) img <> removeItem ln j)

linkList :: Text -> [NavLink] -> Html
linkList ln = formList ln "link" (NavLink "" "/") $ \j l ->
  fieldset' ("Link " <> num (j + 1)) (
    elAttr "div" [("class", "row")] (ipt "text" (ix ln j "label") "Label" (navLabel l)
       <> ipt "text" (ix ln j "href") "Link" (navHref l)) <> removeItem ln j)

removeItem :: Text -> Int -> Html
removeItem ln i = btn "danger" ("del-" <> ln <> "-" <> num i) "Remove"

imgFields :: Text -> Maybe ImageRef -> Html
imgFields pfx mimg = fieldset' "Figure" (imgInner (\f -> pfx <> "-" <> f) (fromMaybe (ImageRef Nothing "" 1.5 360) mimg))

imgInner :: (Text -> Text) -> ImageRef -> Html
imgInner k img =
  elAttr "div" [("class","image-picker")] (ipt "text" (k "src") "Image URL" (orEmpty (imgSrc img)))
    <> ipt "text" (k "caption") "Caption" (imgCaption img)
    <> elAttr "details" [("class","photo-size")] (
         el "summary" (esc "Frame size")
         <> elAttr "div" [("class", "row")] (
              ipt "number" (k "aspect") "Width ÷ height" (numT (imgAspect img))
              <> ipt "number" (k "cap") "Max height (px)" (numT (imgCap img))))

ctaFields :: Text -> Maybe Cta -> Html
ctaFields pfx mcta =
  let Cta l h = fromMaybe (Cta "" "") mcta
   in fieldset' "Button (optional — leave label blank for none)" $
        elAttr "div" [("class", "row")] (ipt "text" (pfx <> "-label") "Label" l <> ipt "text" (pfx <> "-href") "Link" h)

-- ---------------------------------------------------------------------------
-- Theme editor
-- ---------------------------------------------------------------------------

themeEditorPage :: Theme -> Maybe Text -> Html
themeEditorPage th fl =
  editorDoc "Theme" $
    elAttr "div" [("class","wrap studio-workspace")] (
      flash fl <> el "h1" (esc "Theme")
      <> elAttr "div" [("class","edit-grid")] (
        elAttr "div" [("class","edit-sidebar")] (
          elAttr "form" [("method","post"),("action","/admin/theme"),("class","card edit-fields"),("data-editor","theme")] $
            hidden "revision" (themeRevision th) <> htmlConcat
                    [ ipt "text" "name" "Name" (themeName th)
                    , el "h2" (esc "Palette")
                    , colorRow "bg" "Background" (themeBg th)
                    , colorRow "fg" "Text" (themeFg th)
                    , colorRow "accent" "Accent" (themeAccent th)
                    , colorRow "muted" "Muted" (themeMuted th)
                    , colorRow "border" "Rules / borders" (themeBorder th)
                    , el "h2" (esc "Typography")
                    , ipt "text" "mastFont" "Masthead font stack" (themeMastFont th)
                    , ipt "text" "displayFont" "Headline font stack" (themeDisplayFont th)
                    , ipt "text" "bodyFont" "Body font stack" (themeBodyFont th)
                    , ipt "text" "fontUrl" "Webfont URL (optional)" (orEmpty (themeFontUrl th))
                    , el "h2" (esc "Geometry")
                    , elAttr "div" [("class", "row")] $
                        selField "density" "Density" [("airy", "Airy"), ("cozy", "Cozy"), ("compact", "Compact")] (densityTag (themeDensity th))
                          <> ipt "number" "maxWidth" "Max width (px)" (T.pack (show (themeMaxWidth th)))
                          <> ipt "number" "radius" "Corner radius (px)" (T.pack (show (themeRadius th)))
                    , editActions "Publish theme"
                    ])
         <> previewPane "/"))
  where
    colorRow name lbl (Color c) =
      elAttr "div" [("class", "inline"), ("style", "margin:6px 0")] $
        voidElAttr "input" [("type", "color"), ("data-color",name), ("value", hexOf c), ("aria-label", "Choose " <> lbl)]
          <> elAttr "div" [("style", "flex:1")] (ipt "text" name lbl c)

-- ---------------------------------------------------------------------------
-- Media library (uploads)
-- ---------------------------------------------------------------------------

-- | The photo library: a multi-file drag-and-drop uploader that compresses
-- photos in the browser before they travel (canvas re-encode, capped at
-- 2000px; iPhone HEIC is converted — in the browser when it can decode it,
-- else by the server), the grid of uploaded photos with copy-the-URL and
-- delete, and the read-only photos that shipped with the site.
mediaLibraryPage :: [MediaEntry] -> [MediaEntry] -> Maybe Text -> Html
mediaLibraryPage entries builtins fl =
  editorDoc "Media" $
    elAttr "div" [("class", "wrap media-workspace")] (
      flash fl
      <> elAttr "header" [("class","page-head")] (
          el "h1" (esc "Media")
          <> elAttr "label" [("class","field")] (
             voidElAttr "input" [("type","search"),("aria-label","Find a photo"),("placeholder","Find a photo…"),("id","find-photo")]))
      <> uploaderCard
      <> elAttr "div" [("id","library"),("class","stack")] (libraryCard <> builtinCard))
  where
    uploaderCard = elAttr "form" [("id","upload"),("class","card"),("action","/admin/upload")
      ,("method","post"),("enctype","multipart/form-data")] (
       elAttr "label" [("class","drop"),("id","drop")] (
         icon "plus" <> el "strong" (esc "Drop photos here or choose files")
         <> voidElAttr "input" [("type","file"),("name","file"),("id","pick"),("multiple",""),("accept","image/*,.heic,.heif,.avif")])
       <> elAttr "label" [("class","inline"),("hidden",""),("id","compress-row")] (
          voidElAttr "input" [("type","checkbox"),("id","docompress"),("checked","")]
          <> el "span" (esc "Optimise large photos for the web"))
       <> elAttr "button" [("type","submit"),("class","primary")] (esc "Upload")
       <> elAttr "ul" [("id","uplog"),("aria-live","polite")] mempty)
    libraryCard =
      elAttr "div" [("class", "card")] $
        el "h2" (esc ("Your uploads (" <> T.pack (show (length entries)) <> ")"))
          <> ( case entries of
                 [] -> elAttr "p" [("class", "muted")] (esc "Nothing here yet \x2014 photos you upload will appear in this grid.")
                 es -> elAttr "div" [("class", "mediagrid")] (htmlConcat (map (mediaCard True "/media/") es))
             )
    builtinCard =
      elAttr "div" [("class", "card")] $
        el "h2" (esc ("Built-in photos (" <> T.pack (show (length builtins)) <> ")"))
          <> elAttr "p" [("class", "hint")] (esc "These photos are included with your site. Reuse them in any section.")
          <> ( case builtins of
                 [] -> mempty
                 es -> elAttr "div" [("class", "mediagrid")] (htmlConcat (map (mediaCard False "/assets/") es))
             )
    mediaCard deletable prefix e =
      let url = prefix <> component (meName e)
       in elAttr "div" [("class", "mediacard")] $
            htmlConcat
              [ elAttr "a" [("href", url), ("target", "_blank")] (voidElAttr "img" [("src", url), ("loading", "lazy"), ("alt", meName e)])
              , elAttr "div" [("class", "meta")] (elAttr "code" [] (esc (meName e)) <> esc (", " <> fmtBytes (meBytes e)))
              , elAttr "div" [("class", "bar")] $
                  elAttr "button" [("type", "button"), ("data-copy-url", url)] (esc "Copy URL")
                    <> ( if deletable
                           then elAttr "form" [("method", "post"), ("action", "/admin/media/delete"),("data-confirm","Delete “" <> meName e <> "” from the library? This will break any links to this photo.")] (hidden "name" (meName e) <> btn "danger" "delete" "Delete")
                           else mempty
                       )
              ]

fmtBytes :: Integer -> Text
fmtBytes n
  | n >= 1048576 = T.pack (show (n `div` 1048576)) <> "." <> T.pack (show ((n `mod` 1048576) * 10 `div` 1048576)) <> " MB"
  | n >= 1024 = T.pack (show (n `div` 1024)) <> " KB"
  | otherwise = T.pack (show n) <> " B"

-- Pure parsers: form params -> SectionSpec / Theme
-- ---------------------------------------------------------------------------

-- | Parse a submitted section form back into a 'SectionSpec' of the same kind as
-- @old@ (the kind is fixed; the owner only edits content).
parseSection :: SectionSpec -> [(Text, Text)] -> SectionSpec
parseSection old ps = case old of
  Masthead{} -> Masthead (req "title") (opt "tagline")
  CompactMasthead{} -> CompactMasthead (req "title") (opt "tagline")
  NavStrip{} -> NavStrip (links "links") (bool "sticky")
  Ribbon{} -> Ribbon (links "links")
  Hero{} -> Hero (HeroContent (opt "kicker") (req "headline") (opt "dek") (opt "body") (img "img") (cta "cta"))
  FeatureSplit{} -> FeatureSplit (dbl "rho" 0.62) (dbl "gutter" 28) (stories "main") (stories "rail")
  StoryRow{} -> StoryRow (stories "stories")
  ProductGrid{} -> ProductGrid (opt "title") (opt "intro") (products "products")
  StripeCatalog{} -> StripeCatalog (opt "title") (opt "intro")
  ScheduleClass{} -> scheduleClass (opt "title") (opt "intro") (max 0 (intF "maxWeekly" 0)) (slots "slots")
  UpcomingClasses{} -> UpcomingClasses (opt "title") (opt "intro") (filter (not . T.null) (map T.strip (T.lines (req "priceIds")))) (areaFilters "areaFilters") []
  RichColumns{} -> RichColumns (opt "title") (texts "columns")
  Gallery{} -> Gallery (opt "title") (images "images")
  CtaBand{} -> CtaBand (req "headline") (opt "body") (cta "cta")
  Contact{} -> Contact (req "title") (opt "body") (opt "email")
  ProseSection{} -> ProseSection (opt "kicker") (opt "headline") (req "body")
  FooterBand{} -> FooterBand (req "text")
  IncludePartial{} -> IncludePartial (req "partial")
  where
    g k = lookup k ps
    req k = fromMaybe "" (g k)
    areaFilters k =
      [ AreaFilter (T.strip lbl) (T.strip (T.drop 1 rest))
      | line <- T.lines (req k)
      , let (lbl, rest) = T.breakOn "=" line
      , not (T.null rest), not (T.null (T.strip lbl)), not (T.null (T.strip (T.drop 1 rest)))
      ]
    opt k = case fmap T.strip (g k) of Just v | not (T.null v) -> Just v; _ -> Nothing
    bool k = case g k of Just "on" -> True; Just "true" -> True; _ -> False
    dbl k d = maybe d id (g k >>= readD)
    intF k d = maybe d round (g k >>= readD)
    count ln = min 1000 (max 0 (fromMaybe 0 (g (ln <> "-count") >>= readInt)))
    stories ln = [pStory ln j | j <- [0 .. count ln - 1]]
    products ln = [pProduct ln j | j <- [0 .. count ln - 1]]
    slots ln = [pSlot ln j | j <- [0 .. count ln - 1]]
    pSlot ln j =
      SlotSpec
        { slotDate = T.strip (fromMaybe "" (g (ix ln j "date")))
        , slotStart = T.strip (fromMaybe "" (g (ix ln j "start")))
        , slotEnd = T.strip (fromMaybe "" (g (ix ln j "end")))
        , slotArea = T.strip (fromMaybe "" (g (ix ln j "area")))
        , slotCap = max 1 (maybe 6 round (g (ix ln j "cap") >>= readD))
        , slotTaken = 0
        , slotDescription = T.strip (fromMaybe "" (g (ix ln j "description")))
        }
    texts ln = [fromMaybe "" (g (ix ln j "text")) | j <- [0 .. count ln - 1]]
    images ln = [pImage (\f -> ix ln j f) | j <- [0 .. count ln - 1]]
    links ln = [NavLink (fromMaybe "" (g (ix ln j "label"))) (fromMaybe "/" (g (ix ln j "href"))) | j <- [0 .. count ln - 1]]
    img pfx = optionalImage (\f -> pfx <> "-" <> f)
    optionalImage key = let image = pImage key in
      if imgSrc image == Nothing && T.null (imgCaption image) && imgAspect image == 1.5 && imgCap image == 360
      then Nothing else Just image
    cta pfx =
      let l = T.strip (fromMaybe "" (g (pfx <> "-label")))
          h = fromMaybe "" (g (pfx <> "-href"))
       in if T.null l then Nothing else Just (Cta l h)
    pStory ln j =
      Story
        { storyKicker = opt (ix ln j "kicker")
        , storyHeadline = fromMaybe "" (g (ix ln j "headline"))
        , storyHref = opt (ix ln j "href")
        , storyDek = opt (ix ln j "dek")
        , storyByline = opt (ix ln j "byline")
        , storyTimestamp = opt (ix ln j "timestamp")
        , storyImage = optionalImage (\f -> ix ln j ("img-" <> f))
        , storyImageSticky = bool (ix ln j "sticky")
        , storyBody = opt (ix ln j "body")
        }
    pProduct ln j =
      Product
        { prodName = fromMaybe "" (g (ix ln j "name"))
        , prodBlurb = fromMaybe "" (g (ix ln j "blurb"))
        , prodPrice = parsePrice (fromMaybe "0" (g (ix ln j "price"))) (fromMaybe "eur" (g (ix ln j "currency")))
        , prodImage = optionalImage (\f -> ix ln j ("img-" <> f))
        , prodBuy = BuyTarget (let t = T.strip (fromMaybe "" (g (ix ln j "buy"))) in if T.null t then "item-" <> T.pack (show j) else t)
        , prodAvailability = if bool (ix ln j "onsale") then OnSale else NotOffered
        }
    pImage key =
      ImageRef
        { imgSrc = case fmap T.strip (g (key "src")) of Just v | not (T.null v) -> Just v; _ -> Nothing
        , imgCaption = fromMaybe "" (g (key "caption"))
        , imgAspect = maybe 1.5 id (g (key "aspect") >>= readD)
        , imgCap = maybe 360 id (g (key "cap") >>= readD)
        }

-- | The \"Add these classes\" action: expand the availability-builder fields
-- into slots and append them to a @scheduleClass@ section (a no-op for any
-- other kind, or when the range/windows are empty).
appendGeneratedSlots :: [(Text, Text)] -> SectionSpec -> SectionSpec
appendGeneratedSlots ps (ScheduleClass t i mw ss cs) =
  ScheduleClass t i mw (ss <> generated) cs
  where
    look k = T.strip (fromMaybe "" (lookup k ps))
    days = [j | j <- [0 .. 6], lookup ("gen-day-" <> T.pack (show j)) ps == Just "on"]
    windows =
      [ (s, e)
      | (s, e) <-
          [ (look "gen-aft-start", look "gen-aft-end")
          , (look "gen-eve-start", look "gen-eve-end")
          ]
      , not (T.null s)
      , not (T.null e)
      ]
    cap = maybe 6 round (readD (look "gen-cap"))
    generated
      | T.null (look "gen-from") || T.null (look "gen-to") = []
      | otherwise = generateSlots (look "gen-from") (look "gen-to") days windows (look "gen-area") cap
appendGeneratedSlots _ s = s

-- | Parse the theme form (field by field, falling back to the current theme).
parseTheme :: Theme -> [(Text, Text)] -> Theme
parseTheme th ps =
  th
    { themeName = req "name" (themeName th)
    , themeBg = col "bg" (themeBg th)
    , themeFg = col "fg" (themeFg th)
    , themeAccent = col "accent" (themeAccent th)
    , themeMuted = col "muted" (themeMuted th)
    , themeBorder = col "border" (themeBorder th)
    , themeMastFont = req "mastFont" (themeMastFont th)
    , themeDisplayFont = req "displayFont" (themeDisplayFont th)
    , themeBodyFont = req "bodyFont" (themeBodyFont th)
    , themeFontUrl = case fmap T.strip (lookup "fontUrl" ps) of Just v | not (T.null v) -> Just v; Just _ -> Nothing; Nothing -> themeFontUrl th
    , themeDensity = dens (lookup "density" ps)
    , themeMaxWidth = dimension "maxWidth" (themeMaxWidth th)
    , themeRadius = dimension "radius" (themeRadius th)
    }
  where
    req k d = case fmap T.strip (lookup k ps) of Just v | not (T.null v) -> v; _ -> d
    col k (Color d) = Color (req k d)
    dimension k d = maybe d round (lookup k ps >>= readD)
    dens (Just "airy") = Airy
    dens (Just "compact") = Compact
    dens (Just "cozy") = Cozy
    dens _ = themeDensity th

-- ---------------------------------------------------------------------------
-- Small parsing/format helpers
-- ---------------------------------------------------------------------------

readD :: Text -> Maybe Double
readD t = case reads (fixup (T.unpack (T.strip t))) of [(d, "")] | not (isNaN d || isInfinite d) && abs d <= 1000000000 -> Just d; _ -> Nothing
  where
    fixup ('.' : r) = '0' : '.' : r
    fixup ('-' : '.' : r) = '-' : '0' : '.' : r
    fixup x = x

readInt :: Text -> Maybe Int
readInt t = case reads (T.unpack (T.strip t)) of [(n, "")] -> Just n; _ -> Nothing

numT :: Double -> Text
numT d
  | d == fromIntegral r = T.pack (show r)
  | otherwise = T.pack (show d)
  where
    r = round d :: Int

currencyOptions :: [(Text, Text)]
currencyOptions = [(currencyCode c, T.toUpper (currencyCode c)) | c <- [EUR, GBP, USD, JPY]]

priceToInput :: Price -> (Text, Text)
priceToInput p =
  let c = centsInt (priceAmount' p)
      cur = priceCurrency p
      amt
        | cur == JPY = T.pack (show c)
        | otherwise = let (q, r) = c `divMod` 100 in T.pack (show q) <> "." <> pad2 r
   in (amt, currencyCode cur)
  where
    pad2 n = if n < 10 then "0" <> T.pack (show n) else T.pack (show n)
    priceAmount' (Price a _) = a

parsePrice :: Text -> Text -> Price
parsePrice amt code =
  let cur = fromMaybe EUR (currencyOfCode code)
      d = maybe 0 id (readD amt)
      n
        | cur == JPY = max 0 (round d)
        | otherwise = max 0 (round (d * 100))
   in Price (Cents n) cur

hexOf :: Text -> Text
hexOf c = if "#" `T.isPrefixOf` c && T.length c == 7 then c else "#888888"
