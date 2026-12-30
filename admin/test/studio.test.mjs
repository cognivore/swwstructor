// AI-generated JavaScript, model GPT-6, reasoning effort unavailable.
// Own the entire lifecycle: tests cannot be pointed at a live site. No
// public network, payment credentials, real customers, or persistent state.
import test from "node:test"
import assert from "node:assert/strict"
import {chromium} from "playwright"
import {mkdtemp, mkdir, readFile, rm, writeFile} from "node:fs/promises"
import {tmpdir} from "node:os"
import {join, resolve} from "node:path"
import {spawn, execFileSync} from "node:child_process"
import {randomBytes} from "node:crypto"
import {createServer} from "node:net"
import {setTimeout as delay} from "node:timers/promises"
import {once} from "node:events"
import {fileURLToPath} from "node:url"

const root = fileURLToPath(new URL("../../",import.meta.url))
const chrome = () => process.env.CHROMIUM || execFileSync("which",["chromium"],{encoding:"utf8"}).trim()
const server = () => process.env.SWW_SERVER ? resolve(process.env.SWW_SERVER) : join(root,"result/bin/swwstructor-server")
const section = {section:"prose",kicker:"Spring",headline:"New workshops",body:"We make **tea** together."}
const fixture = {
  title:"The classroom",description:"An example",footer:"",nav:[],partials:[],
  theme:{...JSON.parse(await readFile(join(root,"sites/nyt/site.json"),"utf8")).theme,fontUrl:null},
  pages:[
    {path:"/",title:"Home",sections:[section]},
    {path:"/events",title:"Events",sections:[section]},
    {path:"/other",title:"Other",sections:[{...section,body:"Different."}]}
  ]
}

async function fixtureServer(t) {
  const dir = await mkdtemp(join(tmpdir(),"studio-test-"))
  const probe = createServer().listen(0,"127.0.0.1")
  await once(probe,"listening")
  const port = probe.address().port
  await new Promise(done=>probe.close(done))
  const baseURL = "http://127.0.0.1:"+port
  const password = randomBytes(24).toString("hex")
  const store = join(dir,"data","site.json")
  await mkdir(join(dir,"data"))
  await writeFile(join(dir,"site.json"),JSON.stringify(fixture))
  const env = {
    PATH:process.env.PATH,SWW_BIND:"127.0.0.1",SWW_SITE_DIR:dir,SWW_DATA_DIR:join(dir,"data"),
    SWW_BOOKING_CALENDAR_ENABLED:"false",SWW_MASTER_KEY:randomBytes(32).toString("hex"),
    SWW_ADMIN_PASSWORD:password,BASE_URL:baseURL,PORT:String(port)
  }
  let child
  async function start() {
    child = spawn(server(),[],{cwd:root,stdio:"ignore",env})
    let error
    child.on("error",err=>{ error = err })
    await eventually(async()=> {
      if (error || child.exitCode !== null || child.signalCode)
        throw error || new Error("Fixture failed to start. Check the demo site and SWW_SERVER.")
      return (await fetch(baseURL+"/health").catch(()=>null))?.ok
    },"start server")
  }
  async function stop(signal) {
    if (!child?.pid || child.exitCode !== null || child.signalCode) return
    const exited = once(child,"exit")
    child.kill(signal)
    await exited
  }
  async function crashAndRestart() {
    await stop("SIGKILL")
    assert.equal(child.signalCode,"SIGKILL","The test must interrupt the actual server process")
    await start()
  }
  t.after(async () => {
    await stop("SIGTERM")
    await rm(dir,{recursive:true,force:true})
  })
  await start()
  const browser = await chromium.launch({executablePath:chrome(),headless:true,args:["--disable-dev-shm-usage"]})
  t.after(()=>browser.close())
  const errors = []
  async function login() {
    const ctx = await browser.newContext({baseURL,viewport:{width:1440,height:960}})
    await ctx.route("**/*",route=>new URL(route.request().url()).origin === baseURL ? route.continue() : route.abort())
    const page = await ctx.newPage()
    page.setDefaultTimeout(5000)
    page.on("pageerror",e=>errors.push(e.message))
    await page.goto("/admin/login")
    await page.locator("#studio-password").fill(password)
    await page.locator("button[type=submit]").click()
    await page.waitForURL("**/admin")
    return page
  }
  return {login,errors,baseURL,store,crashAndRestart,content:async()=>JSON.parse(await readFile(store,"utf8"))}
}

async function eventually(check,label) {
  for (let i=0;i<100;i++) {
    if (await check()) return
    await delay(65)
  }
  assert.fail("Timed out waiting for "+label)
}

async function ready(page,url) {
  await page.goto(url)
  await eventually(async()=>/^(Published|New draft|Draft synced)$/.test(await page.locator(".save-status").innerText()),"initial draft")
}
const synced = page => eventually(async()=>await page.locator(".save-status").innerText()==="Draft synced","server receipt")
const writer = page => page.locator(".ProseMirror").first()
const editor = "/admin/section?path=/&i=0"
const publish = page => page.locator("[data-editor] button[value=save]").click()

test("synced drafts, publications and their history survive process loss", {timeout:45000}, async t => {
  const {login,errors,content,crashAndRestart} = await fixtureServer(t)
  const before = await content()
  const title = "Spring tea · 春のお茶"
  const first = await login()
  await ready(first,editor)
  await first.locator("[name=headline]").fill(title)
  await writer(first).click()
  await first.keyboard.press("Control+End")
  await first.keyboard.type(" Bring a friend.")
  await synced(first)
  await crashAndRestart()
  await first.context().close()
  assert.deepEqual(await content(),before,"A synced draft must stay unpublished on restart")

  // Each login creates a clean browser profile. Recovery must come from
  // persistent storage even when the device and its journal are gone.
  const next = await login()
  await ready(next,editor)
  await synced(next)
  assert.equal(await next.locator("[name=headline]").inputValue(),title)
  assert.equal(await writer(next).innerText(),"We make tea together. Bring a friend.")
  assert.equal(await writer(next).locator("strong").innerText(),"tea")
  const receipt = next.waitForResponse(r=>r.request().method()==="POST" && new URL(r.url()).pathname==="/admin/section")
  await publish(next)
  assert.ok((await receipt).ok(),"The server must acknowledge publication before the crash")
  await crashAndRestart()
  await next.context().close()

  const last = await login()
  await last.goto("/")
  await last.getByText(title,{exact:true}).waitFor()
  assert.equal((await content()).pages[0].sections[0].headline,title)
  await last.goto("/admin/history")
  await last.locator(".version-row").first().click()
  await last.locator(".restore-row form button[type=submit]").first().click()
  await last.locator("#studio-confirm[open] [value=confirm]").click()
  await eventually(async()=>(await content()).pages[0].sections[0].headline===section.headline,"restore after restart")
  assert.deepEqual(await content(),before)
  assert.deepEqual(errors,[])
})

test("Studio collaboration, reuse and recovery", {timeout:120000}, async t => {
  const {login,errors,baseURL,content,store} = await fixtureServer(t)
  const a = await login(), b = await login()
  const api = a.context().request
  const original = await content()
  const read = async path => (await api.get(path)).text()
  const post = (path,form,headers={}) => api.post(path,{form,headers:{Origin:baseURL,...headers},maxRedirects:0})

  await t.test("login, command palette, scriptless preview and draft-only section creation",async()=> {
    assert.equal((await fetch(baseURL+"/admin/editor/v1/drafts",{redirect:"manual"})).status,302)
    await a.keyboard.press("Control+k")
    await a.locator("#studio-commands[open] input").fill("Events")
    await a.keyboard.press("Enter")
    await a.waitForURL("**/admin/page?path=/events")
    await ready(a,"/admin/section?path=/&new=prose")
    await a.frameLocator("iframe").locator("[data-current]").first().waitFor()
    const html = await read("/admin/render?path=/")
    assert.ok(!html.includes("<script"))
    await a.locator("input[name=headline]").fill("Only a draft")
    await synced(a)
    await a.frameLocator("iframe").getByText("Only a draft").first().waitFor()
    assert.deepEqual(await content(),original)
    await a.goto("/admin")
    await a.locator("#studio-drafts a").first().click()
    await a.locator("input[name=headline]").waitFor()
    await eventually(async()=>await a.locator("input[name=headline]").inputValue()==="Only a draft","resume new section")
  })

  await t.test("two offline authors merge rich text, formatting and ordinary fields",async()=> {
    await Promise.all([ready(a,editor),ready(b,editor)])
    assert.equal(await writer(a).locator("strong").innerText(),"tea")
    await Promise.all([a.context().setOffline(true),b.context().setOffline(true)])
    await writer(a).locator("p").click({position:{x:1,y:8}})
    await a.keyboard.press("Control+Home")
    await a.keyboard.press("Control+i")
    await a.keyboard.type("Today ")
    await writer(b).click()
    await b.keyboard.press("Control+End")
    await b.keyboard.type(" Join us.")
    await a.locator("input[name=headline]").fill("Morning workshops")
    await b.locator("input[name=kicker]").fill("June")
    await Promise.all([a.context().setOffline(false),b.context().setOffline(false)])
    await Promise.all([synced(a),synced(b)])
    for (const p of [a,b]) {
      await eventually(async()=>
        (await writer(p).innerText()).includes("Today We make tea together. Join us.") &&
        await p.locator("input[name=headline]").inputValue()==="Morning workshops" &&
        await p.locator("input[name=kicker]").inputValue()==="June", "merged edits")
      assert.equal(await writer(p).locator("em").textContent(),"Today ")
    }
    assert.deepEqual(await content(),original)
    await a.reload()
    await eventually(async()=> (await writer(a).innerText()).includes("Join us."),"rich recovery after reload")
    await a.locator(".source-toggle").click()
    assert.match(await a.locator("textarea[name=body]").inputValue(),/\*Today \*We make \*\*tea\*\* together\. Join us\./)
  })

  await t.test("late and foreign writes are refused, history preserves the previous content",async()=> {
    const key = await a.locator("form[data-editor] [name=revision]").inputValue()
    const params = await a.locator("form[data-editor]").evaluate(f=>Object.fromEntries(new FormData(f)))
    const location = "/admin/editor/v1/drafts/"+key+"?scope=section&path=/&i=0"
    const version = (await api.get(location)).headers()["x-studio-draft"]
    assert.ok(version && version!=="none")
    const saved = await (await api.get(location)).text()
    const copy = JSON.parse(saved)
    for (const data of ["truncated", {...copy,version:2}, {...copy,state:"%%%"},
      {...copy,key:"another"}, {...copy,fields:{}}, {...copy,fields:{revision:"wrong"}}]) {
      const attempt = await api.post(location,{headers:{"X-Studio-Draft":version,Origin:baseURL},data})
      assert.equal(attempt.status(),400)
      const after = await api.get(location)
      assert.equal(after.headers()["x-studio-draft"],version)
      assert.equal(await after.text(),saved)
    }
    assert.equal((await post(editor,params)).status(),409)
    assert.equal((await post(editor,{...params,draftVersion:version},{Origin:"https://other.invalid"})).status(),403)
    assert.equal((await post(editor,{revision:key,draftVersion:version,type:"prose"})).status(),400)
    assert.deepEqual(await content(),original)
    await publish(a)
    await eventually(async()=> (await content()).pages[0].sections[0].headline==="Morning workshops","publication")
    assert.ok((await read("/")).includes("<em>Today </em>We make <strong>tea</strong> together. Join us."))
    assert.equal((await post(editor,{...params,draftVersion:version})).status(),409)
    assert.equal((await api.post(location,{headers:{"X-Studio-Draft":version},data:"late"})).status(),409)
    await a.goto("/admin/history")
    await a.locator(".version-row").first().click()
    const restore = await a.locator(".restore-row form").first().evaluate(f=>Object.fromEntries(new FormData(f)))
    assert.equal(restore.scope,"container")
    assert.equal((await post("/admin/history/restore",restore)).status(),303)
    assert.deepEqual(await content(),original)
    assert.equal((await post("/admin/history/restore",restore)).status(),409)
  })

  await t.test("all identical copies link to a single definition and follow the editor back to the source",async()=> {
    await ready(a,editor)
    await a.locator(".edit-reuse summary").click()
    await a.locator(".share-block [name=name]").fill("Welcome")
    await a.locator(".share-block [name=all]").check()
    await a.locator(".share-block button").click()
    await a.waitForURL(/admin\/page\?path=.*Welcome/)
    const linked = await content()
    assert.equal(linked.partials[0].name,"Welcome")
    assert.equal(linked.pages[0].sections[0].partial,"Welcome")
    assert.equal(linked.pages[1].sections[0].partial,"Welcome")
    assert.equal(linked.pages[2].sections[0].body,"Different.")
    await a.goto("/admin/page?path=/events")
    await a.frameLocator("iframe").getByText("New workshops").click()
    await a.waitForURL(/admin\/section\?path=.*Welcome/)
    await a.locator("input[name=headline]").fill("One source")
    await synced(a)
    await publish(a)
    await eventually(async()=> (await read("/events")).includes("One source"),"shared page update")
    assert.ok((await read("/")).includes("One source"))
    assert.ok(!(await read("/other")).includes("One source"))
  })

  await t.test("local recovery, media chooser, insert, reorder, remove and undo",async()=> {
    const path = "/admin/section?path=/&new=gallery"
    await ready(a,path)
    await a.context().setOffline(true)
    await a.locator("[name=images-0-caption]").fill("First")
    await a.locator("button[value=add-images]").click()
    await a.locator("[name=images-1-caption]").fill("Second")
    await a.locator("[aria-label='Move up image 2']").click()
    await a.locator("[aria-label='Remove image 1']").click()
    await a.locator(".draft-undo button").first().click()
    assert.equal(await a.locator("[name=images-0-caption]").inputValue(),"Second")
    assert.equal(await a.locator("[name=images-1-caption]").inputValue(),"First")
    const c = await a.context().newPage()
    await a.close()
    await c.context().setOffline(false)
    await ready(c,path)
    assert.equal(await c.locator("[name=images-0-caption]").inputValue(),"Second")
    await c.locator(".image-picker button").first().click()
    await c.locator("dialog.media-picker[open] input[type=file]").setInputFiles({
      name:"logo.png",mimeType:"image/png",
      buffer:Buffer.from("iVBORw0KGgoAAAANSUhEUgAAAAEAAAABCAQAAAC1HAwCAAAAC0lEQVR42mP8/x8AAwMCAO+jRZkAAAAASUVORK5CYII=","base64")
    })
    await eventually(async()=>(await c.locator("[name=images-0-src]").inputValue()).startsWith("/media/"),"image chosen")
    await synced(c)
    await publish(c)
    await eventually(async()=> (await content()).pages[0].sections.length === 2,"gallery publication")
    const live = (await content()).pages[0].sections[1]
    assert.deepEqual(live.images.map(x=>x.caption),["Second","First"])
    await c.close()
  })

  await t.test("an external file change is preserved",async()=> {
    await ready(b,"/admin/section?path=/other&i=0")
    const live = await readFile(store,"utf8")
    await writeFile(store,live+"\n")
    await b.locator("input[name=headline]").fill("Unpublished")
    await synced(b)
    await publish(b)
    await eventually(async()=> (await b.locator(".draft-message").innerText()).includes("outside Studio"),"file conflict")
    assert.equal(await readFile(store,"utf8"),live+"\n")
  })
  assert.deepEqual(errors,[])
})
