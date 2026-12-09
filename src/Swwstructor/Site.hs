{-# LANGUAGE OverloadedStrings #-}

-- | The render pipeline — the one place the layout interpreter (geometry) and
-- the content interpreter (HTML) compose, generalised from the reference renderer so
-- the branding comes from a 'Theme' value rather than hard-coded CSS.
--
-- 'renderStageWith' runs @StickyWM.solveWith@ over a section's layout 'Document'
-- to get a rectangle per window, then for each placed window runs
-- 'Swwstructor.Block.HtmlBlock' on that window's 'Block' — one
-- absolutely-positioned @div@ per @(rect, html)@ pair. The two-pass measure
-- (analytic first paint, then re-pack with real DOM heights) and the sticky
-- automaton are driven by the same dependency-free client script the reference
-- app uses, faithful to @StickyWM.Sticky.stickyStep@.
module Swwstructor.Site
  ( Analytics (..)
  , Tracker (..)
  , Insights (..)
  , pageContentWidth
  , pagePad
  , renderStage
  , renderStageWith
  , renderFullPage
  , renderStaticPage
  , renderChrome
  , simplePage
  , messagePage
  ) where

import Data.Map.Strict (Map)
import qualified Data.Map.Strict as M
import Data.Text (Text)
import qualified Data.Text as T
import Swwstructor.Block (Block, HtmlBlock (runHtmlBlock), buildBlock, heading, paragraph)
import Swwstructor.Html
  ( Html
  , el
  , elAttr
  , esc
  , htmlConcat
  , rawHtml
  , voidElAttr
  )
import Swwstructor.Templates (Section (secBlocks, secLayout))
import Swwstructor.Theme (Theme, themeCss, themeFontLink, themeMaxWidth)
import StickyWM
  ( Ctx (Ctx)
  , Placement
  , Rect (..)
  , Viewport (..)
  , Win
  , WinType (Figure)
  , build
  , solveWith
  , totalHeight
  , wId
  , wRefs
  , wSticky
  , wType
  , winTypeTag
  )

-- | The page gutter (each side). The stage is this much narrower than the
-- viewport and centred.
pagePad :: Double
pagePad = 32

-- | The content width the layout is solved at: viewport minus gutters, floored
-- at 320 and capped at the theme's max width so the page never over-stretches.
pageContentWidth :: Theme -> Viewport -> Double
pageContentWidth th vp =
  min (fromIntegral (themeMaxWidth th)) (max 320 (vpW vp - 2 * pagePad))

-- | The solved stage with no overrides (analytic measure / first paint / no-JS).
renderStage :: Theme -> Section -> Viewport -> Html
renderStage th = renderStageWith th M.empty

-- | The solved stage, packed with measured-height overrides (window id → real
-- pixel height). The @\/layout@ POST endpoint feeds this true DOM heights so
-- packing is exact and boxes never overlap.
renderStageWith :: Theme -> Map String Double -> Section -> Viewport -> Html
renderStageWith th overrides section vp =
  let contentW = pageContentWidth th vp
      placements = solveWith (Ctx vp overrides) (build (secLayout section)) contentW
      blocks = secBlocks section
      stageH = totalHeight placements + pagePad
      boxes = htmlConcat (map (renderBox blocks) placements)
   in elAttr
        "div"
        [ ("class", "sww-stage")
        , ("style", "position:relative;height:" <> px stageH <> ";width:" <> px contentW <> ";margin:0 auto;")
        ]
        boxes

-- | A complete HTML document: theme stylesheet, the solved stage, the footer,
-- and the relayout/sticky client.
renderFullPage :: Theme -> Maybe Analytics -> Text -> Maybe Text -> Section -> Viewport -> Html
renderFullPage th an title footer section vp =
  renderDocument th an title footer (el "main" (renderStage th section vp) <> relayoutScript th)

-- | A static, self-contained render (no relayout client) — for previewing a
-- partial/header/footer in the admin, where there is no public URL for the
-- client script to re-solve against. Shows the analytic first-paint layout.
renderStaticPage :: Theme -> Text -> Section -> Viewport -> Html
renderStaticPage th title section vp =
  renderChrome th title (el "main" (renderStage th section vp))

-- | One placed window → one absolutely-positioned div whose inner HTML is the
-- 'HtmlBlock' rendering of that window's 'Block'.
renderBox :: Map String Block -> Placement -> Html
renderBox blocks (w, r) =
  let inner = case M.lookup (wId w) blocks of
        Just b -> runHtmlBlock (buildBlock b :: HtmlBlock)
        Nothing -> mempty
   in elAttr
        "div"
        ( [ ("class", "sww-win sww-win-" <> winClass w)
          , ("id", T.pack (wId w))
          , ("data-win", T.pack (wId w))
          , ("style", boxStyleFor w r)
          ]
            <> stickyAttrs w
        )
        inner

-- | Carry the sticky model to the client: which windows pin, the pin offset, and
-- the referrer ids that define the container (the client derives the release
-- point = the bottom of that container).
stickyAttrs :: Win -> [(Text, Text)]
stickyAttrs w = case wSticky w of
  Nothing -> []
  Just off ->
    [ ("data-sticky", "1")
    , ("data-sticky-offset", T.pack (show (round off :: Int)))
    , ("data-sticky-refs", T.pack (unwords (wRefs w)))
    ]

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
renderDocument th an title footer body =
  rawHtml "<!DOCTYPE html>"
    <> elAttr
      "html"
      [("lang", "en")]
      ( htmlConcat
          [ el "head" (headContent th an title)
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
-- Privacy Control or Do Not Track). See "Swwstructor.Server.Insights" for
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
-- "Swwstructor.Server.Insights" for the format and what each field means.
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
-- The client: re-solve at the real width + drive sticky
-- ---------------------------------------------------------------------------

-- | A dependency-free client that re-solves the layout at the device width
-- (server-side, via @\/layout?w=@) on load and on resize, measures true DOM
-- heights to re-pack exactly, and drives the sticky automaton — faithful to
-- @StickyWM.Sticky.stickyStep@ (three phases, hysteresis GAP). Ported from the
-- reference app with @sww-@ class names and the theme's max width.
relayoutScript :: Theme -> Html
relayoutScript th =
  rawHtml $
    T.concat
      [ "<script>(function(){var MAX=" <> T.pack (show (themeMaxWidth th)) <> ";var lastW=-1;"
      , "var bookingValues={},bookingJump=false;"
      , "function readBookingLink(){var m=/^#booking=([A-Z0-9]{4}-[A-Z0-9]{4})$/.exec(location.hash);if(m){bookingValues.code=m[1];bookingJump=true;}if(location.hash==='#redeem')bookingJump=true;}readBookingLink();"
      , "document.addEventListener('input',function(e){var f=e.target;if(f.closest&&f.closest('form.sww-sched')&&f.name){bookingValues[f.name]=f.value;}});"
      , "document.addEventListener('change',function(e){var f=e.target;if(f.closest&&f.closest('form.sww-sched')&&f.name){bookingValues[f.name]=f.value;}});"
      , "function fillBooking(stage){var form=stage.querySelector('form.sww-sched');if(!form)return;"
      , "form.querySelectorAll('input').forEach(function(f){if(Object.prototype.hasOwnProperty.call(bookingValues,f.name)){if(f.type==='radio')f.checked=f.value===bookingValues[f.name];else f.value=bookingValues[f.name];}});"
      , "if(bookingJump){bookingJump=false;form.scrollIntoView({block:'start'});}}"
      , "window.addEventListener('hashchange',function(){readBookingLink();var s=document.querySelector('.sww-stage');if(s)fillBooking(s);});"
      -- Selection belongs to the visitor, not a particular server-rendered
      -- stage. Keep it across font/viewport layout passes and re-check it
      -- against whichever dates and prices the latest stage offers.
      -- classDates holds the visitor's anchor (a slot id, or nothing: the
      -- earliest classes); classFilters the chosen venue chip. Wide screens
      -- show a window of three around the anchor (one before, one after,
      -- clamped at either end); narrow ones show the anchor alone.
      , "var classDates={},classPrices={},classFilters={},classStrip={};"
      , "function fillClassPrice(form){var selected=form.querySelector('input[name=price]:checked');if(!selected)return;"
      , "form.querySelector('input[name=expectedAmount]').value=selected.dataset.amount;form.querySelector('input[name=expectedCurrency]').value=selected.dataset.currency;"
      , "form.querySelector('.sww-class-submit').textContent='Book '+form.dataset.bookDate+' — '+selected.dataset.priceLabel;}"
      , "function slotOfCard(card){return card.querySelector('input[name=slot]').value;}"
      , "function perOf(group){var w=group.clientWidth;return w?Math.max(3,Math.min(7,Math.floor((w-80)/50))):7;}"
      , "function shownOf(group){var f=classFilters[group.dataset.upcoming]||'',cards=Array.from(group.querySelectorAll('[data-class-card]'));"
      , "var shown=cards.filter(function(c){return !f||c.dataset.classFilter===f;});return shown.length?shown:cards;}"
      , "function fillUpcoming(stage){stage.querySelectorAll('[data-upcoming]').forEach(function(group){"
      , "var key=group.dataset.upcoming,redeem=group.dataset.upcomingMode==='redeem',cards=Array.from(group.querySelectorAll('[data-class-card]'));if(!cards.length)return;"
      , "group.classList.add('sww-upcoming-enhanced');"
      , "var f=classFilters[key]||'';if(f&&!group.querySelector('[data-class-filter-chip=\"'+f+'\"]'))f='';classFilters[key]=f;"
      , "var shown=shownOf(group);"
      -- A redemption window's choice is the form's slot radio: it survives
      -- stage swaps in bookingValues, and a chip that hides it clears it.
      , "var pick=redeem&&shown.some(function(c){return slotOfCard(c)===bookingValues.slot;})?bookingValues.slot:null;if(redeem&&!pick)delete bookingValues.slot;"
      , "if(!cards.some(function(c){return slotOfCard(c)===classDates[key];}))delete classDates[key];var ai=shown.findIndex(function(c){return slotOfCard(c)===classDates[key];});"
      , "var cur=shown[Math.max(ai,0)],start=ai<0?0:Math.max(0,Math.min(ai-1,shown.length-3)),win=shown.slice(start,start+3);"
      , "cards.forEach(function(card){card.classList.toggle('sww-class-current',card===cur);card.classList.toggle('sww-class-inwin',win.indexOf(card)>=0);"
      , "if(redeem){var r=card.querySelector('input[name=slot]');r.required=false;r.checked=slotOfCard(card)===pick;return;}"
      , "var form=card.querySelector('form'),slot=slotOfCard(card);"
      , "var prices=Array.from(form.querySelectorAll('input[name=price]'));var selected=prices.find(function(p){return p.value===classPrices[slot];})||prices[0];"
      , "if(selected){selected.checked=true;classPrices[slot]=selected.value;fillClassPrice(form);}});"
      -- The strip is one row of as many squares as fit (at most a week's
      -- seven) between earlier / later arrows: the page the visitor paged
      -- to (classStrip), else the page holding the anchor.
      , "var per=perOf(group),pages=Math.ceil(shown.length/per),page=classStrip[key];if(page===undefined)page=Math.floor(Math.max(ai,0)/per);page=Math.max(0,Math.min(page,pages-1));"
      , "var onPage=shown.slice(page*per,page*per+per);"
      , "var pickCard=pick?cards.find(function(c){return slotOfCard(c)===pick;}):null,focusCard=pickCard&&onPage.indexOf(pickCard)>=0?pickCard:cur;"
      , "group.querySelectorAll('[data-class-index]').forEach(function(tab){var card=group.querySelector('[data-class-card=\"'+tab.dataset.classIndex+'\"]');"
      , "tab.dataset.out=shown.indexOf(card)<0?'1':'';tab.hidden=onPage.indexOf(card)<0;tab.classList.toggle('sww-class-date-inwin',win.indexOf(card)>=0);"
      , "var active=redeem?slotOfCard(card)===pick:card===cur;tab.setAttribute('aria-checked',active?'true':'false');tab.tabIndex=card===focusCard?0:-1;});"
      , "var months=[];onPage.forEach(function(c){var m=group.querySelector('[data-class-index=\"'+c.dataset.classCard+'\"]').dataset.month;if(months.indexOf(m)<0)months.push(m);});"
      , "var cap=group.querySelector('.sww-class-month');if(cap)cap.textContent=months.length>1?months[0]+' \x2013 '+months[months.length-1]:(months[0]||'');"
      , "group.querySelectorAll('[data-class-page]').forEach(function(b){var to=page+Number(b.dataset.classPage);b.hidden=pages<2;b.disabled=to<0||to>=pages;});"
      , "group.querySelectorAll('[data-class-filter-chip]').forEach(function(chip){chip.setAttribute('aria-pressed',chip.dataset.classFilterChip===f?'true':'false');});});}"
      , "function chooseClass(tab,focus){var group=tab.closest('[data-upcoming]');var card=group.querySelector('[data-class-card=\"'+tab.dataset.classIndex+'\"]');if(!card)return;"
      , "classDates[group.dataset.upcoming]=slotOfCard(card);delete classStrip[group.dataset.upcoming];if(group.dataset.upcomingMode==='redeem')bookingValues.slot=slotOfCard(card);var stage=group.closest('.sww-stage');fillUpcoming(stage);"
      , "if(focus)tab.focus();settle(stage,lastW,null,0,focus?tab.id:null);}"
      -- Paging turns only the row of dates: the cards, the choice and the
      -- page height stay put, so nothing moves under the visitor. Tapping a
      -- date (or a chip) is what changes the cards.
      , "function pageClasses(btn){var group=btn.closest('[data-upcoming]'),key=group.dataset.upcoming,per=perOf(group),shown=shownOf(group),pages=Math.ceil(shown.length/per),at=classStrip[key];"
      , "if(at===undefined){var ai=shown.findIndex(function(c){return slotOfCard(c)===classDates[key];});at=Math.floor(Math.max(ai,0)/per);}"
      , "var to=at+Number(btn.dataset.classPage);if(to<0||to>=pages)return;classStrip[key]=to;fillUpcoming(group.closest('.sww-stage'));}"
      , "function chooseFilter(chip){var group=chip.closest('[data-upcoming]'),key=group.dataset.upcoming,f=chip.dataset.classFilterChip;"
      , "classFilters[key]=classFilters[key]===f?'':f;delete classStrip[key];var stage=group.closest('.sww-stage');fillUpcoming(stage);"
      , "settle(stage,lastW,null,0,chip.id);}"
      , "document.addEventListener('click',function(e){if(!e.target.closest)return;var tab=e.target.closest('[data-class-index]');if(tab){chooseClass(tab,true);return;}"
      , "var pg=e.target.closest('[data-class-page]');if(pg){pageClasses(pg);return;}"
      , "var chip=e.target.closest('[data-class-filter-chip]');if(chip)chooseFilter(chip);});"
      , "document.addEventListener('keydown',function(e){var tab=e.target.closest&&e.target.closest('[data-class-index]');if(!tab)return;"
      , "var tabs=Array.from(tab.parentElement.querySelectorAll('[data-class-index]')).filter(function(t){return t.dataset.out!=='1';}),i=tabs.indexOf(tab),n=i;"
      , "if(e.key==='ArrowRight')n=(i+1)%tabs.length;else if(e.key==='ArrowLeft')n=(i+tabs.length-1)%tabs.length;else if(e.key==='Home')n=0;else if(e.key==='End')n=tabs.length-1;else return;"
      , "e.preventDefault();chooseClass(tabs[n],true);});"
      , "document.addEventListener('change',function(e){var f=e.target;if(!f.matches||!f.matches('.sww-class-book input[name=price]'))return;"
      , "var form=f.closest('form');classPrices[form.querySelector('input[name=slot]').value]=f.value;fillClassPrice(form);});"
      -- A card picked by hand shows on the strip. Hidden radios cannot carry
      -- the browser's required-field prompt, so the window asks itself.
      , "document.addEventListener('change',function(e){var f=e.target;if(f.name!=='slot'||!f.closest||!f.closest('[data-upcoming-mode=redeem]'))return;"
      , "f.form.querySelectorAll('input[name=slot]').forEach(function(r){r.setCustomValidity('');});fillUpcoming(f.closest('.sww-stage'));});"
      , "document.addEventListener('submit',function(e){var form=e.target,group=form.querySelector&&form.querySelector('.sww-upcoming-enhanced[data-upcoming-mode=redeem]');"
      , "if(!group||form.querySelector('input[name=slot]:checked'))return;e.preventDefault();"
      , "var r=group.querySelector('.sww-class-current input[name=slot]');if(r){r.setCustomValidity('Choose a class first.');r.reportValidity();}});"
      , "function apply(html){var cur=document.querySelector('.sww-stage');if(!cur)return null;"
      , "var tmp=document.createElement('div');tmp.innerHTML=html;var next=tmp.firstElementChild;"
      , "if(next){cur.replaceWith(next);fillUpcoming(next);return next;}return null;}"
      , "function measure(stage){var o={};var bs=stage.querySelectorAll('.sww-win');"
      , "for(var i=0;i<bs.length;i++){var b=bs[i];var id=b.getAttribute('data-win');if(!id)continue;"
      , "if(/sww-win-(figure|mast|nav)/.test(b.className))continue;"
      , "var mh=b.style.minHeight;b.style.minHeight='0px';"
      , "o[id]=Math.ceil(b.getBoundingClientRect().height);b.style.minHeight=mh;}return o;}"
      , "var GAP=24;"
      , "function sstep1(p,pin,rel,s){"
      , "if(p==='before')return s>=pin?'pinned':'before';"
      , "if(p==='pinned'){if(s<=pin-GAP)return 'before';if(s>=rel)return 'after';return 'pinned';}"
      , "return s<=rel-GAP?'pinned':'after';}"
      -- A scroll event can jump many pixels (or the stage can be swapped in at
      -- depth, e.g. the font-ready relayout), so run the automaton to a fixed
      -- point per event — stepping once per event can strand a figure pinned
      -- over the content below it.
      , "function sstep(p,pin,rel,s){for(var k=0;k<3;k++){var q=sstep1(p,pin,rel,s);if(q===p)break;p=q;}return p;}"
      , "function setupSticky(stage){var its=[];var bs=stage.querySelectorAll('[data-sticky=\"1\"]');"
      , "for(var i=0;i<bs.length;i++){var b=bs[i];"
      , "var off=parseFloat(b.getAttribute('data-sticky-offset'))||12;"
      , "var refs=(b.getAttribute('data-sticky-refs')||'').split(/\\s+/);"
      , "var top0=parseFloat(b.style.top)||0;var left0=b.style.left;var w0=b.style.width;"
      , "var h=b.getBoundingClientRect().height;var cb=top0+h;"
      , "for(var j=0;j<refs.length;j++){var rf=refs[j]&&document.getElementById(refs[j]);"
      , "if(rf)cb=Math.max(cb,rf.offsetTop+rf.offsetHeight);}"
      -- No travel = nothing to ride (the figure is as tall as its container):
      -- pinning could only overlap neighbours, so leave it in normal flow.
      , "if(cb-h-top0>6)its.push({el:b,off:off,top0:top0,left0:left0,w0:w0,h:h,cb:cb,ph:'before'});}"
      , "if(!its.length){window.__swwFrame=null;return;}"
      , "var sdoc=stage.getBoundingClientRect().top+window.pageYOffset;"
      , "function frame(){var s=window.pageYOffset;var sl=stage.getBoundingClientRect().left;"
      , "for(var i=0;i<its.length;i++){var it=its[i];"
      , "var pin=sdoc+it.top0-it.off;var rel=sdoc+it.cb-it.h-it.off;"
      , "it.ph=sstep(it.ph,pin,rel,s);var e=it.el;"
      , "if(it.ph==='pinned'){e.style.position='fixed';e.style.top=it.off+'px';"
      , "e.style.left=(sl+(parseFloat(it.left0)||0))+'px';e.style.width=it.w0;e.setAttribute('data-pinned','1');}"
      , "else if(it.ph==='after'){e.style.position='absolute';e.style.top=(it.cb-it.h)+'px';"
      , "e.style.left=it.left0;e.style.width=it.w0;e.removeAttribute('data-pinned');}"
      , "else{e.style.position='absolute';e.style.top=it.top0+'px';e.style.left=it.left0;"
      , "e.style.width=it.w0;e.removeAttribute('data-pinned');}}}"
      , "window.__swwFrame=frame;"
      , "if(!window.__swwBound){window.__swwBound=1;var tk=0;window.addEventListener('scroll',function(){"
      , "if(tk)return;tk=requestAnimationFrame(function(){tk=0;if(window.__swwFrame)window.__swwFrame();});},{passive:true});}"
      , "frame();}"
      -- Measure -> solve -> re-measure until heights converge (<=2px drift,
      -- max 3 solves). One pass is not enough when metrics move under us —
      -- most commonly a webfont arriving after the first measure — and any
      -- under-measured box would leave the next window overlapping it.
      , "function same(a,b){if(!b)return false;for(var k in a){if(Math.abs(a[k]-(b[k]||0))>2)return false;}return true;}"
      -- Re-fill any revealed email after a stage swap (the widget in the fresh
      -- server HTML is always the unrevealed button).
      , "function finish(stage){stage.style.visibility='visible';setupSticky(stage);"
      , "fillBooking(stage);if(window.__swwFillReveal)window.__swwFillReveal();}"
      , "function settle(stage,w,prev,n,focusId){"
      , "var ov=measure(stage);"
      , "if(n>=3||same(ov,prev)){finish(stage);if(focusId){var focusEl=document.getElementById(focusId);if(focusEl)focusEl.focus({preventScroll:true});}return;}"
      , "fetch('/layout',{method:'POST',headers:{'Content-Type':'application/json'},"
      , "body:JSON.stringify({w:w,path:location.pathname,overrides:ov})}).then(function(r){return r.text();})"
      , ".then(function(h2){var s2=apply(h2);if(s2){if(!focusId)s2.style.visibility='hidden';settle(s2,w,ov,n+1,focusId);}else{finish(stage);}})"
      , ".catch(function(){finish(stage);});}"
      , "function relayout(force){"
      , "var w=Math.min(document.documentElement.clientWidth||window.innerWidth||1180,MAX);"
      , "if(!force&&w===lastW)return;lastW=w;"
      , "fetch('/layout?w='+w+'&path='+encodeURIComponent(location.pathname)).then(function(r){return r.text();}).then(function(h){"
      , "var stage=apply(h);if(!stage)return;stage.style.visibility='hidden';"
      , "settle(stage,w,null,0);"
      , "}).catch(function(){var s=document.querySelector('.sww-stage');if(s)finish(s);});}"
      , "var t;window.addEventListener('resize',function(){clearTimeout(t);t=setTimeout(function(){relayout(false);},200);});"
      , "var init=document.querySelector('.sww-stage');if(init){fillUpcoming(init);init.style.visibility='hidden';}"
      , "relayout(true);"
      -- fonts.ready can resolve before any webfont was even requested, so also
      -- re-solve whenever a batch of fonts actually finishes loading.
      , "if(document.fonts){document.fonts.ready.then(function(){relayout(true);});"
      , "if(document.fonts.addEventListener){document.fonts.addEventListener('loadingdone',function(){relayout(true);});}}"
      , "})();</script>"
      ]
