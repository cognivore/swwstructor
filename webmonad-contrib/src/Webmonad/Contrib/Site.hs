{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TemplateHaskell #-}

-- | Two renderers for the same layout document. Native clients and the
-- @/layout@ endpoint get explicit solved rectangles. Public pages and editor
-- previews use the responsive interpretation so browser measurements, font
-- loads and viewport changes require no new HTTP request.
module Webmonad.Contrib.Site
  ( Analytics (..)
  , Tracker (..)
  , Insights (..)
  , PageMode (..)
  , Publication (..), defaultPublication, renderPublication, renderPublicationWithFrames
  , pageContentWidth
  , pagePad
  , renderStage
  , renderStageWith
  , renderStageUsing
  , renderResponsiveStage
  , renderFullPage
  , renderPreviewPage
  , renderPageWith
  , renderStaticPage
  , renderStaticPageWith
  , renderStaticPageUsing
  , renderChrome
  , simplePage
  , messagePage
  ) where

import Data.FileEmbed (embedStringFile, makeRelativeToProject)
import Data.List (find)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as M
import Data.Text (Text)
import qualified Data.Text as T
import Webmonad.Contrib.Block
  ( Block (..), Classes, HtmlBlock (runHtmlBlock), buildBlock, defaultClasses
  , PageRole (..), inPage, heading, paragraph, previewBlock, renderBlock, withPhotoFrames
  )
import Webmonad.Contrib.Html
  ( Html
  , el
  , elAttr
  , esc
  , htmlConcat
  , rawHtml
  , voidElAttr
  )
import Webmonad.Contrib.Content (SectionSpec)
import Webmonad.Contrib.Edit (sectionTagOf)
import Webmonad.Contrib.Framing (PhotoFrame)
import Webmonad.Contrib.Responsive (figureStyle, runResponsiveSections)
import Webmonad.Contrib.Templates (Section (secBlocks, secLayout), renderSections)
import Webmonad.Contrib.Theme (Theme, themeCss, themeFontLink, themeMaxWidth)
import StickyWM
  ( Ctx (Ctx)
  , Rect (..)
  , Viewport (..)
  , Win
  , WinType (Figure)
  , build
  , hysteresisGap
  , leaves
  , solveWith
  , totalHeight
  , wId
  , wRefs
  , wSticky
  , wType
  , winTypeTag
  )

-- | Outer gutter, in CSS pixels. Shrink the gutter before shrinking a
-- 320px column. A device narrower still gets the whole available width.
pagePad :: Double
pagePad = 32

minimumColumn :: Double
minimumColumn = 320

pageContentWidth :: Theme -> Viewport -> Double
pageContentWidth th vp =
  max 1 (minimum [fromIntegral (themeMaxWidth th), vpW vp, max minimumColumn (vpW vp - 2 * pagePad)])

-- | An absolute stage with analytic heights.
renderStage :: Theme -> Section -> Viewport -> Html
renderStage th = renderStageWith th M.empty

-- | An absolute stage using measured heights keyed by window ID.
renderStageWith :: Theme -> Map String Double -> Section -> Viewport -> Html
renderStageWith = renderStageUsing (renderBlock defaultClasses)

-- | Native placement with a caller-supplied block interpreter.
renderStageUsing :: (Block -> Html) -> Theme -> Map String Double -> Section -> Viewport -> Html
renderStageUsing draw th overrides section vp =
  let contentW = pageContentWidth th vp
      placements = solveWith (Ctx vp overrides) (build (secLayout section)) contentW
      stageH = totalHeight placements + pagePad
      box (w, r) = renderBox draw section w [("style", boxStyleFor w r)]
   in elAttr
        "div"
        [ ("class", "sww-stage")
        , ("style", "position:relative;height:" <> px stageH <> ";width:" <> px contentW <> ";margin:0 auto;")
        ]
        (htmlConcat (map box placements))

-- | Responsive placement with intrinsic heights, using the same IDs and
-- blocks as 'renderStageUsing'. Include 'themeCss' in the containing page.
renderResponsiveStage :: (Block -> Html) -> Theme -> Section -> Html
renderResponsiveStage draw = renderGroups [] (const draw)

renderGroups :: [Text] -> (Win -> Block -> Html) -> Theme -> Section -> Html
renderGroups kinds draw th section =
  elAttr "div"
    [ ("class", "sww-stage")
    , ("data-responsive", "grid")
    , ("data-sticky-gap", T.pack (show hysteresisGap))
    , ("style", "position:relative;margin:0 auto;padding-bottom:" <> px pagePad
        <> ";width:min(100%," <> px (fromIntegral (max 1 (themeMaxWidth th)))
        <> ",max(" <> px minimumColumn <> ",100% - " <> px (2 * pagePad) <> "));")
    ]
    (runResponsiveSections kinds (build (secLayout section)) (\w -> renderBox (draw w) section w (figureStyle w)))

-- | A preview cannot opt in to analytics, booking enhancements or email
-- scripts. It still renders every block using the same CSS as a public page.
data PageMode = Public (Maybe Analytics) | Preview | Showcase

-- | Deployment-owned presentation. No CMS field accepts executable markup
-- or CSS. A local stylesheet and the current path are optional. Both editor
-- and public pages use the same template names and layout interpreter.
data Publication = Publication
  { publicationClasses :: !Classes
  , publicationStyle :: !(Maybe Text)
  , publicationPath :: !Text
  , publicationDescription :: !(Maybe Text)
  } deriving (Eq, Show)

defaultPublication :: Publication
defaultPublication = Publication defaultClasses Nothing "" Nothing

-- | Compose an already resolved page (including the results of integrations).
-- The interactive showcase uses local examples and never loads analytics.
renderPublication :: Publication -> PageMode -> Theme -> Text -> Maybe Text -> [SectionSpec] -> Html
renderPublication = renderPublicationWithFrames M.empty

-- | Use the framing map from the same site snapshot as the page content.
renderPublicationWithFrames :: Map Text PhotoFrame -> Publication -> PageMode -> Theme -> Text -> Maybe Text -> [SectionSpec] -> Html
renderPublicationWithFrames frames config mode th title footer sections =
  published frames config (map sectionTagOf sections) mode th title footer (renderSections sections)

-- | A complete responsive document. The viewport argument is preserved for
-- source compatibility. The browser's actual viewport governs this layout.
renderFullPage :: Theme -> Maybe Analytics -> Text -> Maybe Text -> Section -> Viewport -> Html
renderFullPage th an = renderPageWith defaultClasses (Public an) th

-- | A script-free, responsive preview for an editor iframe.
renderPreviewPage :: Theme -> Text -> Maybe Text -> Section -> Viewport -> Html
renderPreviewPage = renderPageWith defaultClasses Preview

-- | Choose the host's class copy and routes and whether to enable clients.
renderPageWith :: Classes -> PageMode -> Theme -> Text -> Maybe Text -> Section -> Viewport -> Html
renderPageWith classes mode th title footer section _ =
  published M.empty defaultPublication {publicationClasses = classes} [] mode th title footer section

published :: Map Text PhotoFrame -> Publication -> [Text] -> PageMode -> Theme -> Text -> Maybe Text -> Section -> Html
published frames config kinds mode th title footer section =
  renderDocumentWith extra th analytics title footer $
    banner <> elAttr "main" [("data-page",path) | not (T.null path)] (renderGroups kinds perWindow th section) <> scripts
  where
    path = publicationPath config
    classes = publicationClasses config
    -- Walk in reading order, never lexical ID order (s10 precedes s2).
    firstWith p = wId <$> find (maybe False p . (\w -> M.lookup (wId w) (secBlocks section))) windows
    windows = leaves (secLayout section)
    isTitle BHeading{} = True
    isTitle BHeadingLink{} = True
    isTitle BUpcomingClasses{} = True
    isTitle _ = False
    isImage (BFigureBox _ (Just _)) = True
    isImage _ = False
    primary = firstWith isTitle
    leadImage = firstWith isImage
    role w
      | Just (wId w) == primary = PageTitle
      | Just (wId w) == leadImage = LeadImage
      | otherwise = Ordinary
    perWindow w = withPhotoFrames frames (role w) (inPage path classes draw (role w))
    extra = htmlConcat $
      [voidElAttr "link" [("rel","stylesheet"),("href",href)]
       | Just href <- [publicationStyle config], "/" `T.isPrefixOf` href,
         not ("//" `T.isPrefixOf` href || T.any (== '\\') href)]
      <> [voidElAttr "meta" [("name","description"),("content",desc)]
         | Just desc <- [publicationDescription config], not (T.null desc)]
    (draw, analytics, banner, scripts) = case mode of
      Preview -> (previewBlock classes, Nothing, mempty, mempty)
      Public an -> (renderBlock classes, an, mempty, pageScripts section)
      Showcase ->
        ( previewBlock classes, Nothing
        , elAttr "aside" [("class","sww-showcase"),("aria-label","Private preview")] $
            el "strong" (esc "Preview") <> esc " · Sample dates and prices. No payments or reservations."
        , pageScripts section <> el "script" (rawHtml showcaseJs)
        )

showcaseJs :: Text
showcaseJs = $(makeRelativeToProject "client/showcase.js" >>= embedStringFile)

-- | A fixed-viewport document with analytical placement.
renderStaticPage :: Theme -> Text -> Section -> Viewport -> Html
renderStaticPage th title = renderStaticPageWith th title M.empty

-- | A fixed-viewport document with explicit measured heights.
renderStaticPageWith :: Theme -> Text -> Map String Double -> Section -> Viewport -> Html
renderStaticPageWith = renderStaticPageUsing defaultClasses

renderStaticPageUsing :: Classes -> Theme -> Text -> Map String Double -> Section -> Viewport -> Html
renderStaticPageUsing classes th title overrides section vp =
  renderChrome th title (el "main" (renderStageUsing (previewBlock classes) th overrides section vp))

-- These IDs are also the editor's addresses and the analytics window keys.
renderBox :: (Block -> Html) -> Section -> Win -> [(Text, Text)] -> Html
renderBox draw section w style =
  elAttr "div"
    ( [ ("class", "sww-win sww-win-" <> winClass w)
      , ("id", T.pack (wId w))
      , ("data-win", T.pack (wId w))
      ] <> style <> stickyAttrs w
    )
    (maybe mempty draw (M.lookup (wId w) (secBlocks section)))

-- | Carry the sticky model to the client: which windows pin, the pin offset, and
-- the referrer ids that define the container (the client derives the release
-- point = the bottom of that container).
stickyAttrs :: Win -> [(Text, Text)]
stickyAttrs w = case wSticky w of
  Nothing -> []
  Just off ->
    [ ("data-sticky", "1")
    , ("data-sticky-offset", maybe rendered id (T.stripSuffix ".0" rendered))
    , ("data-sticky-refs", T.pack (unwords (wRefs w)))
    ]
    where rendered = T.pack (show off)

winClass :: Win -> Text
winClass = T.pack . winTypeTag . wType

-- | Figures get a FIXED height (the solved aspect box) + overflow:hidden, so
-- the photo is cover-cropped to exactly the space the solver reserved — a
-- portrait can never stretch its box over the section below. Text windows
-- keep min-height: pass 2 measures their true height and re-packs.
boxStyleFor :: Win -> Rect -> Text
boxStyleFor w r
  | wType w == Figure = boxBase r <> "height:" <> px (rh r) <> ";overflow:hidden;"
  | otherwise = boxBase r <> "min-height:" <> px (rh r) <> ";"

boxBase :: Rect -> Text
boxBase r =
  T.concat
    [ "position:absolute;"
    , "left:" <> px (rx r) <> ";"
    , "top:" <> px (ry r) <> ";"
    , "width:" <> px (rw r) <> ";"
    ]

px :: Double -> Text
px d = T.pack (show (round d :: Int)) <> "px"

-- ---------------------------------------------------------------------------
-- The document shell
-- ---------------------------------------------------------------------------

-- | A bare themed document shell (head + stylesheet + body), no footer or
-- client script — for admin pages and other non-stage chrome.
renderChrome :: Theme -> Text -> Html -> Html
renderChrome th title body =
  renderDocument th Nothing title (Just "") body

renderDocument :: Theme -> Maybe Analytics -> Text -> Maybe Text -> Html -> Html
renderDocument = renderDocumentWith mempty

renderDocumentWith :: Html -> Theme -> Maybe Analytics -> Text -> Maybe Text -> Html -> Html
renderDocumentWith extra th an title footer body =
  rawHtml "<!DOCTYPE html>"
    <> elAttr
      "html"
      [("lang", "en")]
      ( htmlConcat
          [ el "head" (headContent th an title <> extra)
          , el "body" (body <> footerHtml footer)
          ]
      )

-- | Deployment-level analytics. This is /config/, not content — it arrives
-- from the unit's environment, so it never round-trips through @site.json@ and
-- no content edit can drop it. Only public pages carry it; the admin, its
-- previews, checkout pages and invitation links do not.
data Analytics = Analytics
  { anTracker :: !(Maybe Tracker)
  -- ^ a third-party page counter (a self-hosted Plausible, say)
  , anInsights :: !Insights
  -- ^ whether pages carry the first-party interaction recorder
  }
  deriving (Eq, Show)

-- | A Plausible-shaped tracker: the script to run and the domain it reports as.
data Tracker = Tracker
  { trSrc :: !Text
  -- ^ tracker script URL (e.g. a self-hosted Plausible @\/js\/plausible.js@)
  , trDomain :: !Text
  -- ^ the @data-domain@ the tracker reports as (the site's public domain)
  , trInline :: !(Maybe Text)
  -- ^ the tracker's source, to ship /in the page/ instead of loading it from
  -- 'trSrc'. Content blockers filter the well-known script URL, not the bytes,
  -- so inlining is what makes a first-party, cookie-free counter actually count.
  }
  deriving (Eq, Show)

-- | The first-party recorder behind the admin's Insights page: which parts of
-- a page are on screen, what people press, where they leave. It reads no
-- form values, sets no cookie, stores nothing in the browser, sends no
-- identifier, and stays off when the browser asks not to be tracked (Global
-- Privacy Control or Do Not Track). See @Swwstructor.Server.Insights@ for
-- what the server keeps.
data Insights = NoInsights | RecordInteractions
  deriving (Eq, Show)

-- | The analytics markup: the tracker (a plain tag that loads it, or — when
-- the deployment pinned a copy — its own source inlined), then the recorder.
--
-- Inlined, a tracker needs one companion tag. A Plausible-shaped tracker reads
-- its @data-domain@ off @querySelector('[src*=\"<endpoint>\"]')@, i.e. off the
-- script element that loaded it; inline, there is no such element and every
-- event would report a null domain. So we emit the tag it looks for as a data
-- block (a non-JS @type@ makes it inert: the browser never fetches @src@, it is
-- there to be /read/), and the tracker finds its domain exactly as it expects.
analyticsTag :: Maybe Analytics -> [Html]
analyticsTag Nothing = []
analyticsTag (Just a) = trackerTag (anTracker a) <> insightsTag (anInsights a)
  where
    trackerTag Nothing = []
    trackerTag (Just t) = case trInline t of
      Nothing -> [elAttr "script" [("defer", ""), ("data-domain", trDomain t), ("src", trSrc t)] mempty]
      Just js ->
        [ elAttr "script" [("type", "application/json"), ("data-domain", trDomain t), ("src", trSrc t)] mempty
        , elAttr "script" [] (rawHtml js)
        ]
    insightsTag NoInsights = []
    insightsTag RecordInteractions = [elAttr "script" [] (rawHtml insightsJs)]

-- | The recorder. One report per stretch of a page view, sent with
-- @sendBeacon@ when the page is hidden or left; see
-- @Swwstructor.Server.Insights@ for the format and what each field means.
-- Click details are reduced to what the server accepts before sending, so a
-- surprising label degrades to a plain "button" instead of losing the report.
insightsJs :: Text
insightsJs =
  T.concat
    [ "(function(){var n=navigator,d=document;"
    , "if(n.globalPrivacyControl||n.doNotTrack==='1'||!n.sendBeacon||!d.querySelectorAll||!window.URL)return;"
    , "var part=0,ms=0,att={},tot={},reached={},fresh=[],clicks=[],exit=null,last=null,sent=0,deep=0,lc=null,lastAct=Date.now(),lastTick=Date.now();"
    , "function path(h){try{var u=new URL(h,location.href);return u.origin===location.origin?u.pathname:null;}catch(e){return null;}}"
    , "var from=(function(){var r=d.referrer;if(!r)return '';var p=path(r);return p===null?'x':p;})();"
    , "function act(){lastAct=Date.now();}"
    , "['scroll','mousemove','keydown','touchstart','pointerdown','wheel'].forEach(function(t){addEventListener(t,act,{passive:true,capture:true});});"
    , "function depth(){var h=Math.max(d.documentElement.scrollHeight,d.body?d.body.scrollHeight:0);"
    , "var p=h>0?Math.round(Math.min(1,(scrollY+innerHeight)/h)*100):100;if(p>deep)deep=p;}"
    , "addEventListener('scroll',depth,{passive:true});"
    -- Attention: once a second, while the page is visible and the visitor
    -- did something in the last half minute, credit the windows crossing the
    -- middle half of the screen.
    , "function tick(){var now=Date.now(),dt=Math.min(now-lastTick,2000);lastTick=now;"
    , "if(d.visibilityState!=='visible'||now-lastAct>30000)return;ms+=dt;depth();"
    , "var top=innerHeight*0.25,bot=innerHeight*0.75,best=null,bestA=0,ws=d.querySelectorAll('.sww-stage [data-win]');"
    , "for(var i=0;i<ws.length;i++){var r=ws[i].getBoundingClientRect(),a=Math.min(r.bottom,bot)-Math.max(r.top,top);"
    , "if(a>0&&r.width>0){var id=ws[i].getAttribute('data-win');att[id]=(att[id]||0)+dt;tot[id]=(tot[id]||0)+dt;"
    , "if(tot[id]>=1000&&!reached[id]){reached[id]=1;fresh.push(id);}if(a>bestA){bestA=a;best=id;}}}"
    , "if(best)last=best;}"
    , "setInterval(tick,1000);"
    , "function slotIn(el){var s=el&&el.querySelector('input[name=slot]');return s?s.value:'';}"
    -- What a click landed on: page structure only, never what was typed.
    , "function what(t){var e,u;"
    , "if(e=t.closest('[data-class-index]'))return {t:'date',x:slotIn(d.getElementById(e.getAttribute('aria-controls')))};"
    , "if(e=t.closest('[data-class-filter-chip]'))return {t:'venue',x:e.getAttribute('data-class-filter-chip')};"
    , "if(e=t.closest('.sww-class-option')){var o=e.querySelector('input[name=price]');return {t:'ticket',x:o?o.getAttribute('data-price-label')||'':''};}"
    , "if(e=t.closest('.sww-class-submit'))return {t:'book',x:slotIn(e.form)};"
    , "if(e=t.closest('.sww-slotcard'))return {t:'slot',x:slotIn(e)};"
    , "if(e=t.closest('.sww-schedsubmit'))return {t:'reserve'};"
    , "if(e=t.closest('a[href]')){try{u=new URL(e.href,location.href);}catch(_){return {t:'button'};}"
    , "if(u.protocol!=='http:'&&u.protocol!=='https:')return {t:'button'};"
    , "if(u.origin!==location.origin)return {t:'out',x:u.hostname};"
    , "return {t:e.matches('.sww-navlink,.sww-brandlink')?'nav':'link',x:u.pathname};}"
    , "if(e=t.closest('input,textarea,select'))return {t:'field',x:e.name||''};"
    , "if(e=t.closest('button,[role=button],summary,label')){var f=e.closest('form');"
    , "if(f&&/^\\/buy\\//.test(path(f.action)||''))return {t:'buy'};return {t:'button'};}"
    , "return {t:'dead',x:t.closest('img,figure,picture,svg')?'image':t.closest('h1,h2,h3,h4,h5,h6')?'heading':"
    , "t.closest('[data-class-card]')?'card':t.closest('p,li,span,blockquote,em,strong,b,i')?'text':'other'};}"
    , "function fix(c){var x=c.x||'';"
    , "if(c.t==='date'||c.t==='book'||c.t==='slot'){if(!/^[0-9]{4}-[0-9]{2}-[0-9]{2}-[0-9]{4}$/.test(x))return {t:'button'};}"
    , "else if(c.t==='out'){x=x.toLowerCase();if(x.length>100||!/^[a-z0-9][a-z0-9-]*(\\.[a-z0-9-]+)+$/.test(x))return {t:'button'};c.x=x;}"
    , "else if(c.t==='ticket'){x=x.replace(/[^\\u00a3$\\u20ac0-9.,]/g,'').slice(0,12);if(!/[0-9]/.test(x))return {t:'button'};c.x=x;}"
    , "else if(c.t==='field'){c.x=x.replace(/[^A-Za-z_]/g,'').slice(0,24)||'field';}"
    , "else if(c.t==='venue'){if(!/^[0-9]{1,2}$/.test(x)||+x>31)return {t:'button'};}"
    , "else if(c.t==='nav'||c.t==='link'){c.x=x.slice(0,120);}"
    , "return c;}"
    -- A burst of clicks on the same spot is one record with a repeat count.
    , "d.addEventListener('click',function(e){var t=e.target;if(!t||!t.closest)return;"
    , "var c=fix(what(t)),w=t.closest('[data-win]'),now=Date.now();if(w)c.w=w.getAttribute('data-win');"
    , "if(lc&&now-lc.at<800&&Math.abs(e.clientX-lc.x)<40&&Math.abs(e.clientY-lc.y)<40&&lc.c.t===c.t&&lc.c.x===c.x&&lc.c.w===c.w){"
    , "lc.c.n=Math.min((lc.c.n||1)+1,50);lc.at=now;return;}"
    , "if(clicks.length<60)clicks.push(c);lc={c:c,at:now,x:e.clientX,y:e.clientY};"
    , "if((c.t==='nav'||c.t==='link')&&c.x!==location.pathname)exit={k:'link',x:c.x};else if(c.t==='out')exit={k:'out',x:c.x};},true);"
    , "d.addEventListener('submit',function(e){var p=path(e.target.action||location.href);if(p)exit={k:'submit',x:p.slice(0,500)};},true);"
    , "function send(){tick();var b={v:1,p:part,path:location.pathname,w:innerWidth,ms:Math.round(ms),e:exit||{k:'hidden'}};"
    , "if(part===0)b.from=from.slice(0,500);if(deep>sent){b.sf=sent;b.st=deep;sent=deep;}"
    , "var a={},any=false;for(var k in att){a[k]=Math.round(att[k]);any=true;}if(any)b.a=a;"
    , "if(fresh.length)b.re=fresh;if(clicks.length)b.c=clicks;if(last)b.lw=last;"
    , "if(part>0&&!ms&&!clicks.length&&b.sf===undefined&&!exit)return;"
    , "try{n.sendBeacon('/insights',JSON.stringify(b));}catch(e){}"
    , "part++;ms=0;att={};fresh=[];clicks=[];exit=null;lc=null;}"
    , "d.addEventListener('visibilitychange',function(){if(d.visibilityState==='hidden')send();});"
    , "addEventListener('pagehide',send);"
    , "})();"
    ]

headContent :: Theme -> Maybe Analytics -> Text -> Html
headContent th an title =
  htmlConcat
    ( [ voidElAttr "meta" [("charset", "utf-8")]
      , voidElAttr "meta" [("name", "viewport"), ("content", "width=device-width, initial-scale=1")]
      , el "title" (esc title)
      ]
        <> fontLinks
        <> analyticsTag an
        <> [elAttr "style" [] (rawHtml (themeCss th))]
    )
  where
    fontLinks = case themeFontLink th of
      Nothing -> []
      Just href ->
        [ voidElAttr "link" [("rel", "preconnect"), ("href", "https://fonts.googleapis.com")]
        , voidElAttr "link" [("rel", "preconnect"), ("href", "https://fonts.gstatic.com"), ("crossorigin", "")]
        , voidElAttr "link" [("rel", "stylesheet"), ("href", href)]
        ]

footerHtml :: Maybe Text -> Html
footerHtml Nothing = elAttr "footer" [("class", "sww-footer")] (esc "made with swwstructor and the stickywebwm layout engine")
footerHtml (Just "") = mempty
footerHtml (Just t) = elAttr "footer" [("class", "sww-footer")] (esc t)

-- | A minimal branded one-message page — used for @\/success@, @\/cancel@, and
-- friendly error pages. Reuses the Block DSL and the same shell.
simplePage :: Theme -> Maybe Analytics -> Text -> Text -> Html
simplePage th an h body = messagePage th an h (runHtmlBlock (buildBlock (paragraph body) :: HtmlBlock))

-- | Like 'simplePage' but the body is arbitrary (trusted) markup — for pages
-- that need more than one paragraph (a ticket code, a booking summary).
messagePage :: Theme -> Maybe Analytics -> Text -> Html -> Html
messagePage th an h inner =
  renderDocument th an h Nothing $
    elAttr "main" [] $
      elAttr "div" [("class", "sww-page-msg")] $
        runHtmlBlock (buildBlock (heading h) :: HtmlBlock)
          <> inner
          <> elAttr "p" [] (elAttr "a" [("href", "/"), ("class", "sww-navlink")] (esc "\x2190 home"))

-- ---------------------------------------------------------------------------
-- Clients only enhance their own controls. Neither one calculates columns,
-- replaces a subtree or calls a server on resize.
pageScripts :: Section -> Html
pageScripts section =
  (if any hasClasses (secBlocks section) then el "script" (rawHtml classesJs) else mempty)
    <> (if any ((/= Nothing) . wSticky) (leaves (secLayout section)) then el "script" (rawHtml stickyJs) else mempty)
  where
    hasClasses BScheduleForm{} = True
    hasClasses BUpcomingClasses{} = True
    hasClasses (BMuted block) = hasClasses block
    hasClasses _ = False

stickyJs, classesJs :: Text
stickyJs = $(makeRelativeToProject "client/sticky.js" >>= embedStringFile)
classesJs = $(makeRelativeToProject "client/classes.js" >>= embedStringFile)
