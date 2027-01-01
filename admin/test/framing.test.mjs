// AI-assisted browser coverage, model GPT-6, reasoning effort unavailable.
// Fresh loopback showcase, synthetic assets, no connected services.
import test from "node:test"
import assert from "node:assert/strict"
import {spawn,execFileSync} from "node:child_process"
import {createHash,randomBytes} from "node:crypto"
import {once} from "node:events"
import {mkdir,mkdtemp,readFile,rm,writeFile} from "node:fs/promises"
import {createRequire} from "node:module"
import {createServer} from "node:net"
import {tmpdir} from "node:os"
import {join,resolve} from "node:path"
import {setTimeout as delay} from "node:timers/promises"
import {fileURLToPath} from "node:url"
import {chromium} from "playwright"

const root = fileURLToPath(new URL("../../",import.meta.url))
const media = "/admin/editor/v1/media"
const original = {fit:"cover",x:50,y:50,zoom:100}
const cropped = {fit:"cover",x:65,y:72,zoom:125}
const whole = {...original,fit:"contain"}
const picture = fill=>Buffer.from(`<svg xmlns="http://www.w3.org/2000/svg" width="300" height="480">
  <rect width="300" height="480" fill="${fill}"/></svg>`)
const templateBytes = picture("teal"), uploadBytes = picture("purple")
// Same basename in different libraries. Framing belongs to a URL.
const name = "class-"+createHash("sha256").update(uploadBytes).digest("hex").slice(0,12)+".svg"
const shipped = "/assets/"+name, uploaded = "/media/"+name
const gallery = (src,caption,cap,aspect=1)=>({section:"gallery",images:[{src,caption,aspect,cap}]})
const shared = {section:"include",partial:"Workshop"}
const site = {
  title:"Studio",theme:{fontUrl:null},nav:[],
  partials:[{name:"Workshop",sections:[gallery(shipped,"",380)]}],
  pages:[
    {path:"/",title:"Home",sections:[shared,gallery(shipped,"A second use",220,1.5)]},
    {path:"/visit",title:"Visit",sections:[shared,gallery(uploaded,"Our class",250)]}
  ]
}

async function showcase(t) {
  const dir = await mkdtemp(join(tmpdir(),"studio-framing-"))
  let child
  async function stop() {
    if(child?.pid && child.exitCode===null && !child.signalCode) {
      const exited = once(child,"exit")
      child.kill()
      await exited
    }
  }
  t.after(async()=>{await stop(); await rm(dir,{recursive:true,force:true})})
  await mkdir(join(dir,"assets"))
  await writeFile(join(dir,"assets",name),templateBytes)
  await writeFile(join(dir,"site.json"),JSON.stringify(site))
  await writeFile(join(dir,"preview-catalogue.json"),JSON.stringify({data:[{
    name:"Sample pass",images:[],metadata:{sww_seats:"1"},
    default_price:{id:"price_preview_class",type:"one_time",unit_amount:5000,currency:"gbp"}
  }]}))
  const probe = createServer().listen(0,"127.0.0.1")
  await once(probe,"listening")
  const port = probe.address().port
  await new Promise(done=>probe.close(done))
  const baseURL = "http://127.0.0.1:"+port
  const password = randomBytes(24).toString("hex")
  const server = resolve(process.env.SWW_SERVER || join(root,"result/bin/swwstructor-server"))
  const env = {
    PATH:process.env.PATH,PORT:String(port),BASE_URL:baseURL,SWW_BIND:"127.0.0.1",SWW_STAGE:"showcase",
    SWW_SITE_DIR:dir,SWW_DATA_DIR:join(dir,"data"),SWW_MASTER_KEY:randomBytes(32).toString("hex"),
    SWW_PREVIEW_NAME:"Studio",SWW_ADMIN_PASSWORD:password,SWW_BOOKING_CALENDAR_ENABLED:"false"
  }
  async function restart() {
    await stop()
    child = spawn(server,[],{cwd:dir,stdio:"ignore",env})
    let error
    child.on("error",err=>{error=err})
    for(let i=0;i<100;i++) {
      if(error || child.exitCode!==null || child.signalCode) throw error || new Error("Showcase fixture stopped")
      if((await fetch(baseURL+"/health").catch(()=>null))?.ok) return
      await delay(60)
    }
    assert.fail("Showcase fixture did not start")
  }
  await restart()
  return {dir,baseURL,password,restart}
}

async function checkPhotos(page,path,frames) {
  const response = await page.goto(path)
  assert.equal(response.status(),200,path)
  if(path.startsWith("/admin/render")) assert.equal(await page.locator("script").count(),0)
  for(const width of [818,360]) {
    await page.setViewportSize({width,height:820})
    const photos = await page.locator(".sww-img").evaluateAll(images=>Promise.all(images.map(async img=>{
      img.loading = "eager"
      await img.decode()
      const style = getComputedStyle(img)
      const clip = img.closest(".sww-photo")
      const win = img.closest(".sww-win-figure")
      const caption = win.querySelector(".sww-figcap")
      const area = getComputedStyle(win)
      const image = img.getBoundingClientRect(), box = clip.getBoundingClientRect()
      return {
        src:img.getAttribute("src"),alt:img.alt,fit:style.objectFit,position:style.objectPosition,
        zoom:image.width/box.width,
        panX:(box.left-image.left)/box.width,panY:(box.top-image.top)/box.height,
        overflow:getComputedStyle(clip).overflow,clipHeight:clip.offsetHeight,imageHeight:img.offsetHeight,
        height:win.offsetHeight,width:win.offsetWidth,
        available:win.clientHeight-parseFloat(area.paddingTop)-parseFloat(area.paddingBottom)-(caption?.offsetHeight||0)
      }
    })))
    assert.equal(photos.length,frames.length)
    for(const [i,p] of photos.entries()) {
      const {fit,x,y,zoom} = frames[i]
      assert.equal(p.src,i===0 || path==="/" ? shipped : uploaded)
      assert.equal(p.alt,i===0 ? "" : path==="/" ? "A second use" : "Our class")
      assert.equal(p.fit,fit)
      assert.equal(p.position,`${x}% ${y}%`)
      assert.ok(Math.abs(p.zoom-zoom/100)<0.01)
      // Zoom around the selected point so it stays visible, even on an edge.
      assert.ok(Math.abs(p.panX-(zoom/100-1)*x/100)<0.01)
      assert.ok(Math.abs(p.panY-(zoom/100-1)*y/100)<0.01)
      assert.match(p.overflow,/^(hidden|clip)$/)
      // In WebKit, an uncapped square child used to escape below its 380px parent.
      assert.ok(p.clipHeight>0 && Math.abs(p.clipHeight-p.available)<=1,JSON.stringify(p))
      assert.equal(p.imageHeight,p.clipHeight)
    }
    const first = photos[0]
    assert.ok(width===818 ? first.width>380 : first.width<380)
    assert.equal(first.height,Math.min(380,first.width))
    const second = photos[1]
    assert.equal(second.clipHeight,Math.min(path==="/"?220:250, Math.round(second.width/(path==="/"?1.5:1))))
    assert.ok(second.height>second.clipHeight,"the caption should take its own row below the photo")
  }
}

async function checkEditor(t,engine) {
  const {baseURL,password} = await showcase(t)
  const ctx = await engine.newContext({baseURL,viewport:{width:818,height:875},hasTouch:true})
  const failures = []
  await ctx.route("**/*",route=>new URL(route.request().url()).origin===baseURL ? route.continue() : route.abort())
  const post = {headers:{Origin:baseURL},maxRedirects:0}
  assert.equal((await ctx.request.post("/admin/login",{...post,form:{password}})).status(),302)
  const read = async()=> (await (await ctx.request.get(media)).json())[0]
  const page = await ctx.newPage()
  page.setDefaultTimeout(5000)
  page.on("pageerror",e=>failures.push(e.message))
  await page.goto("/admin/media")
  const edit = page.getByRole("button",{name:"Adjust framing for "+name})
  await edit.waitFor()
  await page.locator("#find-photo").fill("home")
  await edit.click()
  const dialog = page.getByRole("dialog",{name:"Adjust framing"})
  const button = name=>dialog.getByRole("button",{name,exact:true})
  const surface = dialog.locator(".frame-surface:enabled")
  const zoom = dialog.getByRole("slider",{name:"Zoom"})
  const save = button("Save framing")
  await surface.waitFor()
  assert.match(await dialog.locator("#frame-scope").innerText(),/Home and Visit/)
  assert.equal(await save.isDisabled(),true)
  const source = dialog.getByLabel("Preview source")
  await button("Phone").waitFor()
  // Home uses this URL twice, once via a shared block. Check both measured
  // crops against the visitor page. The second use has a short height cap.
  const home = source.locator("option").filter({hasText:/^Home/}).first()
  await source.selectOption(await home.getAttribute("value"))
  const referencePage = await ctx.newPage()
  await referencePage.goto("/")
  for (const i of [0,1]) {
    const option = source.locator("option").filter({hasText:"Home · "+(i+1)+" of 2"})
    await source.selectOption(await option.getAttribute("value"))
    for (const [label,width] of [["Phone",390],["Tablet",818],["Desktop",1280]]) {
      await referencePage.setViewportSize({width,height:820})
      const ratio = node=>node.getBoundingClientRect().width/node.getBoundingClientRect().height
      const expected = await referencePage.locator(".sww-photo").nth(i).evaluate(ratio)
      await button(label).click()
      assert.ok(Math.abs(await dialog.locator(".frame-mask").evaluate(ratio)-expected)<0.01,label+" "+i)
      assert.ok(Math.abs(await button(label).locator(".photo-thumb").evaluate(ratio)-expected)<0.02)
    }
  }
  await referencePage.close()
  assert.equal(await page.locator("iframe.frame-measure").count(),0)
  assert.equal(await save.isDisabled(),true)
  await source.selectOption("1")
  await surface.tap({position:{x:24,y:31}})
  const beforeKey = await dialog.locator(".frame-point").evaluate(n=>parseFloat(n.style.left))
  assert.ok(beforeKey<30)
  await surface.press("Shift+ArrowRight")
  assert.equal(await dialog.locator(".frame-point").evaluate(n=>parseFloat(n.style.left)),beforeKey+10)
  await zoom.fill("175")
  for (const width of [1440,818,390,320]) {
    await page.setViewportSize({width,height:width===320?595:840})
    for (const [label,ratio] of [["Site",1],["Wide",16/9],["Square",1],["Portrait",4/5]]) {
      await button(label).click()
      const geometry = await dialog.evaluate(d=>{
        const bounds = sel=>d.querySelector(sel).getBoundingClientRect()
        const clip = bounds(".frame-mask")
        const item = bounds('[aria-pressed=true] .photo-thumb')
        const body = d.querySelector(".frame-body")
        const footer = bounds(".frame-actions")
        return {
          outline:clip.width/clip.height,preview:item.width/item.height,
          overflow:Math.max(body.scrollWidth-body.clientWidth,d.scrollWidth-d.clientWidth),
          footer:footer.bottom<=innerHeight+1
        }
      })
      assert.ok(Math.abs(geometry.outline-ratio)<0.015 && Math.abs(geometry.preview-ratio)<0.015,
        width+" "+label+" "+JSON.stringify(geometry))
      assert.equal(geometry.overflow,0)
      assert.equal(geometry.footer,true)
    }
  }
  await button("Show whole photo").click()
  assert.equal(await zoom.inputValue(),"100")
  assert.equal(await zoom.isDisabled(),true)
  await button("Fill frame").click()
  assert.equal(await zoom.inputValue(),"175")
  await page.keyboard.press("Escape")
  await button("Keep editing").click()
  assert.equal(await zoom.inputValue(),"175")
  assert.deepEqual((await read()).frame,original)
  await page.setViewportSize({width:818,height:880})
  await page.keyboard.press("Control+s")
  await dialog.locator(".frame-note").filter({hasText:"Kept in this tab"}).waitFor()
  page.once("dialog",d=>d.accept())
  await page.reload()
  await edit.click()
  await dialog.locator(".frame-note").filter({hasText:"Recovered"}).waitFor()
  assert.equal(await zoom.inputValue(),"175")
  assert.deepEqual((await read()).frame,original)
  await button("Reset crop").click()
  assert.equal(await save.isDisabled(),true)
  const box = await surface.boundingBox()
  await page.mouse.move(box.x+box.width/2,box.y+box.height/2)
  await page.mouse.down()
  await page.mouse.move(box.x+box.width*.78,box.y+box.height*.68,{steps:5})
  await page.mouse.up()
  await zoom.fill("125")
  // Retry after an interrupted connection without reconstructing the edit.
  await page.route("**/media/frame",r=>r.abort(),{times:1})
  await save.click()
  await dialog.locator(".frame-error").filter({hasText:"still here"}).waitFor()
  assert.equal(await zoom.inputValue(),"125")
  await save.click()
  await dialog.waitFor({state:"detached"})
  const changed = await read()
  assert.ok(Math.abs(changed.frame.x-78)<=1 && Math.abs(changed.frame.y-68)<=1)
  assert.equal(changed.frame.zoom,125)
  await page.reload()
  await edit.click()
  await surface.waitFor()
  assert.equal(await zoom.inputValue(),"125")
  await zoom.fill("135")
  const concurrent = await ctx.request.post(media+"/frame",{...post,form:{url:shipped,revision:changed.revision,...whole}})
  assert.equal(concurrent.status(),200)
  await save.click()
  await button("Keep my edits").click()
  assert.equal(await zoom.inputValue(),"135")
  assert.deepEqual((await read()).frame,whole)
  await button("Cancel").click()
  await button("Discard").click()
  await edit.click()
  assert.equal(await button("Show whole photo").getAttribute("aria-pressed"),"true")
  await button("Cancel").click()
  await page.goto("/admin/section?path=/&i=1")
  const src = page.locator(".image-picker")
  const preview = page.frameLocator(".preview iframe")
  const clip = preview.locator("[data-current] .sww-photo").first()
  await clip.waitFor()
  await src.getByRole("button",{name:"Adjust framing"}).click()
  const reference = await clip.evaluate(c=>c.getBoundingClientRect().width/c.getBoundingClientRect().height)
  const sample = await button("Section").locator(".photo-thumb").evaluate(c=>c.getBoundingClientRect().width/c.getBoundingClientRect().height)
  assert.ok(Math.abs(reference-sample)<0.01)
  assert.equal(await source.inputValue(),"section")
  await source.selectOption({label:"Visit"})
  await button("Tablet").waitFor()
  await source.selectOption("section")
  await button("Section").waitFor()
  await button("Cancel").click()
  await src.getByRole("button",{name:"Use photo ratio"}).click()
  assert.equal(await page.locator('[name="images-0-aspect"]').inputValue(),"0.625")
  assert.equal(await page.locator('[name="images-0-cap"]').inputValue(),"1760")
  await src.getByRole("button",{name:"Adjust framing"}).click()
  await button("Fill frame").click()
  assert.equal(await button("Reset crop").isDisabled(),true)
  await save.click()
  await dialog.waitFor({state:"detached"})
  assert.deepEqual((await read()).frame,original)
  await preview.locator(".sww-img").first().waitFor()
  await page.waitForFunction(()=> {
    const doc = document.querySelector(".preview iframe")?.contentDocument
    const img = doc?.querySelector(".sww-img")
    return img && doc.defaultView.getComputedStyle(img).objectFit==="cover"
  })
  assert.equal(await page.locator('[name="images-0-aspect"]').inputValue(),"0.625")
  assert.deepEqual(failures,[])
}

async function checkPicker(t,engine) {
  const {baseURL,password} = await showcase(t)
  const ctx = await engine.newContext({baseURL,viewport:{width:390,height:844},hasTouch:true})
  t.after(()=>ctx.close())
  await ctx.route("**/*",r=>new URL(r.request().url()).origin===baseURL ? r.continue() : r.abort())
  const post = {headers:{Origin:baseURL},maxRedirects:0}
  assert.equal((await ctx.request.post("/admin/login",{...post,form:{password}})).status(),302)
  const page = await ctx.newPage()
  page.setDefaultTimeout(6000)
  const errors = []
  page.on("pageerror",e=>errors.push(e.message))
  await page.goto("/admin/section?path=/&new=gallery")
  const synced = page.locator(".save-status").filter({hasText:"Draft synced"})
  const row = page.locator(".list-item").first()
  const values = () => row.evaluate(box=>[...box.querySelectorAll("input")].map(i=>i.value))
  const picker = page.getByRole("dialog",{name:"Choose an image"})
  const button = name=>picker.getByRole("button",{name,exact:true})
  const open = async mode=>{
    await row.getByRole("button",{name:"Choose image"}).click()
    await picker.locator(".picker-grid button").first().waitFor()
    assert.equal(await button(mode).getAttribute("aria-pressed"),"true")
    assert.equal(await picker.evaluate(d=>d.scrollWidth-d.clientWidth),0)
  }
  const caption = "Rolling the dough together in a small group"
  await row.locator("[name=images-0-caption]").fill(caption)
  await open("Match photo")
  await picker.locator("input[type=file]").setInputFiles({
    name:"wide.svg",mimeType:"image/svg+xml",buffer:Buffer.from(
      '<svg xmlns="http://www.w3.org/2000/svg" width="600" height="300"><rect width="600" height="300"/></svg>')
  })
  await picker.waitFor({state:"detached"})
  await synced.waitFor()
  const landscape = await values()
  assert.match(landscape[0],/^\/media\/wide-/)
  assert.deepEqual(landscape.slice(1),[caption,"2","550"])

  const uploaded = (await (await ctx.request.get(media)).json()).find(p=>p.url===landscape[0])
  assert.equal((await ctx.request.post(media+"/frame",{...post,form:{
    url:uploaded.url,revision:uploaded.revision,...cropped
  }})).status(),200)

  // Open the picker before the gallery thumbnail can supply dimensions.
  const release = Promise.withResolvers()
  await page.route("**/admin/editor/v1/media",async route=>{await release.promise; await route.continue()},{times:1})
  await page.reload()
  await synced.waitFor()
  try { await open("Match photo") } finally { release.resolve() }
  const zoomed = picker.getByRole("button",{name:/wide-.*svg/})
  await zoomed.getByText("125% zoom").waitFor()
  await page.waitForFunction(()=>document.querySelector(".picker-grid [aria-pressed=true] .photo-thumb")
    ?.style.getPropertyValue("--aspect")==="2")
  assert.equal(await zoomed.locator("img").evaluate(i=>i.style.transform),"scale(1.25)")
  const portrait = button(name)
  const fit = () => portrait.locator("img").evaluate(img=>img.style.objectFit)
  assert.equal(await fit(),"contain")
  await button("Keep frame").click()
  assert.equal(await fit(),"cover")
  const ratio = node=>node.getBoundingClientRect().width/node.getBoundingClientRect().height
  assert.ok(Math.abs(await portrait.locator(".photo-thumb").evaluate(ratio)-2)<0.01)
  await portrait.click()
  assert.deepEqual(await values(),[shipped,caption,"2","550"])
  await row.getByRole("button",{name:"Use photo ratio"}).waitFor()
  await open("Keep frame")
  await button("Cancel").click()
  const undo = page.locator(".draft-undo").getByRole("button",{name:"Undo"})
  await undo.click()
  assert.deepEqual(await values(),landscape)
  await open("Match photo")
  const search = picker.getByRole("searchbox")
  await search.fill(name)
  await search.press("Enter")
  await picker.waitFor({state:"detached"})
  const matched = [shipped,caption,"0.625","1760"]
  assert.deepEqual(await values(),matched)
  await undo.click()
  assert.deepEqual(await values(),landscape)
  await page.locator(".draft-undo").getByRole("button",{name:"Redo"}).click()
  assert.deepEqual(await values(),matched)
  await synced.waitFor()

  // A peer can change a setting while the dialog is open. No late result
  // should replace that crop, even if the URL itself is unchanged.
  await open("Match photo")
  await row.locator("[name=images-0-cap]").evaluate(input=>{
    input.value="180"
    input.dispatchEvent(new Event("input",{bubbles:true}))
  })
  await picker.getByRole("button",{name:/wide-.*svg/}).click()
  await picker.getByText(/changed while/).waitFor()
  assert.deepEqual(await values(),[shipped,caption,"0.625","180"])
  await button("Cancel").click()
  // The ratio already matches. Only the old height limit is cutting it off.
  await row.getByRole("button",{name:"Use photo ratio"}).click()
  assert.deepEqual(await values(),matched)
  await synced.waitFor()
  // A late upload response must never change a cancelled placement.
  const requested = Promise.withResolvers(), reply = Promise.withResolvers()
  await page.route("**/admin/upload?json=1",async route=>{
    requested.resolve()
    await reply.promise
    await route.fulfill({json:{saved:[uploaded.name],errors:[]}}).catch(()=>{})
  },{times:1})
  await open("Match photo")
  await picker.locator("input[type=file]").setInputFiles({name:"late.svg",mimeType:"image/svg+xml",buffer:templateBytes})
  await requested.promise
  await button("Cancel").click()
  reply.resolve()
  await picker.waitFor({state:"detached"})
  assert.deepEqual(await values(),matched)
  const publication = page.waitForResponse(r=>r.request().method()==="POST" && new URL(r.url()).pathname==="/admin/section")
  await page.locator('form[data-editor] button[value=save]').click()
  assert.equal((await publication).status(),200)
  await page.waitForURL(url=>url.pathname==="/admin/section" && url.searchParams.get("i")==="2")
  await page.goto("/")
  for (const width of [320,818,1400,390]) {
    await page.setViewportSize({width,height:844})
    const photo = page.locator(".sww-photo").last()
    assert.ok(Math.abs(await photo.evaluate(ratio)-0.625)<0.002)
    assert.equal(await photo.locator("img").getAttribute("alt"),caption)
  }
  assert.deepEqual(errors,[])
}

test("focus, fit, crop comparisons, conflict recovery and section preview",{timeout:100000},async t=>{
  const executablePath = process.env.CHROMIUM || execFileSync("which",["chromium"],{encoding:"utf8"}).trim()
  const browser = await chromium.launch({executablePath,args:["--disable-dev-shm-usage"]})
  t.after(()=>browser.close())
  await t.test("Chromium",s=>checkEditor(s,browser))
  await t.test("Chromium · new photos and replacements",s=>checkPicker(s,browser))
  if (process.env.WEBKIT) {
    const {webkit} = createRequire(import.meta.url)(process.env.WEBKIT_PLAYWRIGHT || "playwright")
    const safari = await webkit.launch({executablePath:process.env.WEBKIT,timeout:10000})
    t.after(()=>safari.close())
    await t.test("WebKit",s=>checkEditor(s,safari))
    await t.test("WebKit · new photos and replacements",s=>checkPicker(s,safari))
  }
})

test("framing follows the asset across pages, previews, restarts and selective restore",{timeout:60000},async t=>{
  const {dir,baseURL,password,restart} = await showcase(t)
  const executablePath = process.env.CHROMIUM || execFileSync("which",["chromium"],{encoding:"utf8"}).trim()
  const browser = await chromium.launch({executablePath,args:["--disable-dev-shm-usage"]})
  t.after(()=>browser.close())
  const post = {headers:{Origin:baseURL},maxRedirects:0}
  async function session(engine) {
    const ctx = await engine.newContext({baseURL,serviceWorkers:"block"})
    await ctx.route("**/*",route=>new URL(route.request().url()).origin===baseURL ? route.continue() : route.abort())
    assert.equal((await ctx.request.get(media,{maxRedirects:0})).status(),302)
    assert.equal((await ctx.request.post("/admin/login",{...post,form:{password}})).status(),302)
    return ctx
  }
  async function library(ctx) {
    const result = await ctx.request.get(media,{maxRedirects:0})
    assert.equal(result.status(),200)
    const photos = await result.json()
    assert.equal(photos.length,2)
    return [shipped,uploaded].map(url=>photos.find(photo=>photo.url===url))
  }
  async function save(ctx,photo,frame,status=200,extra="") {
    const fields = new URLSearchParams({url:photo.url,revision:photo.revision,...frame})
    const response = await ctx.request.post(media+"/frame",{...post,data:fields.toString()+extra,
      headers:{...post.headers,"Content-Type":"application/x-www-form-urlencoded"}})
    assert.equal(response.status(),status,fields.toString()+extra)
    if(status===200) return response.json()
  }
  const editor = await session(browser), stale = await session(browser)
  const upload = await editor.request.post("/admin/upload?json=1",{...post,multipart:{
    file:{name:"class.svg",mimeType:"image/svg+xml",buffer:uploadBytes}
  }})
  assert.deepEqual(await upload.json(),{saved:[name],errors:[]})
  const [a,b] = await library(editor)
  const [previous] = await library(stale)
  assert.deepEqual(a.ratios,[1.5,1])
  assert.deepEqual(b.ratios,[1])
  for(const [photo,bytes,pages] of [[a,templateBytes,["/","/visit"]],[b,uploadBytes,["/visit"]]]) {
    assert.equal(photo.name,name)
    assert.equal(photo.bytes,bytes.length)
    assert.deepEqual(photo.frame,original)
    assert.deepEqual([...photo.pages].sort(),pages)
    assert.ok(photo.revision)
  }
  for(const bad of [{fit:"stretch"},{x:-1},{y:101},{x:"NaN"},{zoom:99},{zoom:251}]) {
    await save(editor,a,{...cropped,...bad},400)
  }
  const foreign = await editor.request.post(media+"/frame",{maxRedirects:0,headers:{Origin:"https://other.invalid"},
    form:{url:a.url,revision:a.revision,...cropped}})
  assert.equal(foreign.status(),403)
  await save(editor,a,cropped,400,"&x=10")
  await save(editor,{...a,url:"/assets/unknown.svg"},cropped,400)
  await save(editor,{...a,revision:b.revision},cropped,409)
  assert.deepEqual(await library(editor),[a,b])
  const framed = await save(editor,a,cropped)
  assert.notEqual(framed.revision,a.revision)
  assert.deepEqual(framed.ratios,a.ratios)
  assert.deepEqual(framed.frame,cropped)
  assert.deepEqual(await save(editor,framed,cropped),framed)
  await save(stale,previous,whole,409)
  const fitted = await save(editor,b,whole)
  assert.deepEqual(fitted.frame,whole)
  assert.deepEqual(await library(stale),[framed,fitted])

  await restart()
  const fresh = await session(browser)
  assert.deepEqual(await library(fresh),[framed,fitted])
  const saved = JSON.parse(await readFile(join(dir,"data/showcase/site.json"),"utf8"))
  assert.deepEqual(saved.frames,{[shipped]:cropped,[uploaded]:whole})
  assert.deepEqual(JSON.parse(await readFile(join(dir,"site.json"),"utf8")),site)
  assert.deepEqual(await (await fresh.request.get(shipped)).body(),templateBytes)
  assert.deepEqual(await (await fresh.request.get(uploaded)).body(),uploadBytes)
  const page = await fresh.newPage()
  await checkPhotos(page,"/",[cropped,cropped])
  await checkPhotos(page,"/visit",[cropped,whole])
  await checkPhotos(page,"/admin/render?path=/visit",[cropped,whole])
  if(process.env.WEBKIT) {
    // A separately packaged WebKit may need its matching Playwright driver.
    const {webkit} = createRequire(import.meta.url)(process.env.WEBKIT_PLAYWRIGHT || "playwright")
    const safari = await webkit.launch({executablePath:process.env.WEBKIT,timeout:10000})
    t.after(()=>safari.close())
    const tablet = await (await session(safari)).newPage()
    await checkPhotos(tablet,"/visit",[cropped,whole])
    await checkPhotos(tablet,"/admin/render?path=/visit",[cropped,whole])
  }

  await page.goto("/admin/history")
  const review = await page.locator(".version-row").last().getAttribute("href")
  const version = new URL(review,baseURL).searchParams.get("v")
  await checkPhotos(page,"/admin/render?path=/visit&v="+encodeURIComponent(version),[original,original])
  await page.goto(review)
  const form = await page.locator('form[action="/admin/history/restore"]').evaluateAll((forms,url)=>
    forms.map(f=>Object.fromEntries(new FormData(f))).find(f=>f.scope==="frame" && f.path===url),shipped)
  assert.ok(form,"a frame should have its own restore action")
  // Editing another photo while reviewing history must neither block the restore
  // nor lose that edit. A second submission for the restored photo is stale.
  const edge = {fit:"cover",x:0,y:100,zoom:250}
  const latest = await save(fresh,fitted,edge)
  assert.equal((await fresh.request.post("/admin/history/restore",{...post,form})).status(),303)
  assert.equal((await fresh.request.post("/admin/history/restore",{...post,form})).status(),409)
  const [restored,untouched] = await library(fresh)
  assert.deepEqual(restored.frame,original)
  assert.deepEqual(untouched,latest)
  await checkPhotos(page,"/visit",[original,edge])

  // Reframing from another session must preserve the open gallery's Yjs
  // draft. Publishing its caption must in turn keep the new framing.
  const writer = await session(browser)
  const section = await writer.newPage()
  section.setDefaultTimeout(6000)
  await section.goto("/admin/section?path=/&i=1")
  await section.locator(".save-status").filter({hasText:"Published"}).waitFor()
  const caption = "Rolling the dough together"
  await section.locator('form[data-editor] [name="images-0-caption"]').fill(caption)
  await section.locator(".save-status").filter({hasText:"Draft synced"}).waitFor()
  const key = await section.locator("form[data-editor] [name=revision]").inputValue()
  const draft = "/admin/editor/v1/drafts/"+key+"?scope=section&path=/&i=1"
  const before = await writer.request.get(draft)
  assert.equal(before.status(),200)
  assert.equal((await before.json()).fields["images-0-caption"],caption)
  const reframed = await save(fresh,restored,cropped)
  const after = await writer.request.get(draft)
  assert.equal(after.status(),200)
  assert.deepEqual(await after.body(),await before.body())
  const receipt = section.waitForResponse(r=>r.request().method()==="POST" && new URL(r.url()).pathname==="/admin/section")
  await section.locator("form[data-editor] button[value=save]").click()
  assert.equal((await receipt).status(),200)
  assert.deepEqual(await library(writer),[reframed,latest])
  const published = JSON.parse(await readFile(join(dir,"data/showcase/site.json"),"utf8"))
  assert.equal(published.pages[0].sections[1].images[0].caption,caption)
})
