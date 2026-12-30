// AI-assisted browser coverage, model GPT-6, reasoning effort unavailable.
// Only a freshly started loopback showcase with disposable data can be used.
import test from "node:test"
import assert from "node:assert/strict"
import {spawn,execFileSync} from "node:child_process"
import {randomBytes} from "node:crypto"
import {once} from "node:events"
import {mkdtemp,readFile,rm,writeFile} from "node:fs/promises"
import {createServer} from "node:net"
import {tmpdir} from "node:os"
import {join,resolve} from "node:path"
import {setTimeout as delay} from "node:timers/promises"
import {fileURLToPath} from "node:url"
import {chromium} from "playwright"

const root = fileURLToPath(new URL("../../",import.meta.url))
const price = "price_preview_workshop"
async function showcase(t) {
  const dir = await mkdtemp(join(tmpdir(),"studio-showcase-"))
  const data = join(dir,"data")
  const {theme} = JSON.parse(await readFile(join(root,"sites/nyt/site.json"),"utf8"))
  const date = new Date(Date.now()+14*86400000).toISOString().slice(0,10)
  const site = {
    title:"Workshop",description:"Sample",theme:{...theme,fontUrl:null},nav:[],footer:"",partials:[],
    pages:[{path:"/",title:"Home",sections:[
      {section:"prose",headline:"Welcome",body:"Visit the studio."},
      {section:"upcomingClasses",title:"Upcoming dates",priceIds:[price],areaFilters:[]},
      {section:"scheduleClass",title:"Schedule",maxWeekly:3,slots:[
        {date,start:"14:00",end:"16:00",area:"Studio",cap:4,description:"Tea workshop"}
      ]}
    ]}]
  }
  await writeFile(join(dir,"site.json"),JSON.stringify(site))
  await writeFile(join(dir,"preview-catalogue.json"),JSON.stringify({data:[{
    name:"Sample pass",description:"One place",images:[],metadata:{sww_seats:"1"},
    default_price:{id:price,type:"one_time",unit_amount:5000,currency:"gbp"}
  }]}))
  const probe = createServer().listen(0,"127.0.0.1")
  await once(probe,"listening")
  const port = probe.address().port
  await new Promise(done=>probe.close(done))
  const baseURL = "http://127.0.0.1:"+port
  const password = randomBytes(24).toString("hex")
  const server = process.env.SWW_SERVER ? resolve(process.env.SWW_SERVER) : join(root,"result/bin/swwstructor-server")
  const child = spawn(server,[],{cwd:root,stdio:"ignore",env:{
    PATH:process.env.PATH,PORT:String(port),BASE_URL:baseURL,SWW_BIND:"127.0.0.1",SWW_STAGE:"showcase",SWW_PREVIEW_NAME:"Seven",
    SWW_SITE_DIR:dir,SWW_DATA_DIR:data,SWW_MASTER_KEY:randomBytes(32).toString("hex"),SWW_ADMIN_PASSWORD:password
  }})
  let error
  child.on("error",err=>{error=err})
  t.after(async()=>{
    if (child.pid && child.exitCode===null && !child.signalCode) { child.kill(); await once(child,"exit") }
    await rm(dir,{recursive:true,force:true})
  })
  for(let i=0;i<100;i++) {
    if(error || child.exitCode!==null) throw error || new Error("Showcase fixture stopped. Check SWW_SERVER.")
    if((await fetch(baseURL+"/health").catch(()=>null))?.ok) return {baseURL,password,dir,data,site}
    await delay(60)
  }
  assert.fail("Showcase fixture did not start")
}

test("Seven Studio edits stay local and integrations stay disconnected",{timeout:60000},async t=>{
  const {baseURL,password,dir,data,site} = await showcase(t)
  const executablePath = process.env.CHROMIUM || execFileSync("which",["chromium"],{encoding:"utf8"}).trim()
  const browser = await chromium.launch({executablePath,headless:true,args:["--disable-dev-shm-usage"]})
  t.after(()=>browser.close())
  const ctx = await browser.newContext({baseURL,viewport:{width:390,height:800},serviceWorkers:"block"})
  const unexpected = []
  const writes = new Set(["/admin/login","/admin/logout","/admin/upload","/admin/section","/layout"])
  await ctx.route("**/*",route=>{
    const request = route.request()
    const url = new URL(request.url())
    if(url.origin !== baseURL || (!["GET","HEAD"].includes(request.method()) &&
        !writes.has(url.pathname) && !url.pathname.startsWith("/admin/editor/v1/"))) {
      unexpected.push([request.method(),url.origin===baseURL ? url.pathname : "external origin"])
      return route.abort()
    }
    return route.continue()
  })
  const page = await ctx.newPage()
  page.setDefaultTimeout(5000)
  page.on("pageerror",err=>unexpected.push(err.message))
  const ready = async path=>{
    if(path) await page.goto(path)
    await page.locator(".studio-preview-badge").getByText("Seven preview").waitFor()
    assert.equal(await page.evaluate(()=>document.documentElement.scrollWidth>innerWidth),false)
    assert.equal(await page.locator('input[type=password], form[action^="/admin/secrets"], .ops-external').count(),0)
  }
  assert.equal((await ctx.request.get("/admin/environment.json",{maxRedirects:0})).status(),302)
  await page.goto("/admin/login")
  await page.locator("#studio-password").fill(password)
  await page.locator("form button[type=submit]").click()
  await ready()
  assert.deepEqual(await (await ctx.request.get("/admin/environment.json")).json(),
    {schema:"studio.environment.v1",mode:"showcase",label:"Seven"})
  assert.match(await page.locator(".studio-preview-hint").innerText(),/photos and text.*only.*private preview/)
  await page.getByRole("link",{name:"Upload photos"}).click()
  await ready()
  await page.locator("#pick").setInputFiles({name:"sample.png",mimeType:"image/png",
    buffer:Buffer.from("iVBORw0KGgoAAAANSUhEUgAAAAEAAAABCAQAAAC1HAwCAAAAC0lEQVR42mP8/x8AAwMCAO+jRZkAAAAASUVORK5CYII=","base64")})
  await page.locator('#library .mediacard img[src^="/media/"]').first().waitFor()
  assert.equal(await page.locator('form[action="/admin/media/delete"] button').isEnabled(),true)
  await ready("/admin/section?path=/&i=0")
  await page.locator(".save-status").getByText("Published").waitFor()
  await page.locator("[name=headline]").fill("Only on Seven")
  await page.locator(".save-status").getByText("Draft synced").waitFor()
  const published = page.waitForResponse(r=>r.request().method()==="POST" && new URL(r.url()).pathname==="/admin/section")
  await page.locator(".edit-actions button[value=save]").click()
  assert.ok((await published).ok())
  const copy = JSON.parse(await readFile(join(data,"showcase/site.json"),"utf8"))
  assert.equal(copy.pages[0].sections[0].headline,"Only on Seven")
  assert.deepEqual(JSON.parse(await readFile(join(dir,"site.json"),"utf8")),site)
  await assert.rejects(readFile(join(data,"site.json")),{code:"ENOENT"})

  await page.setViewportSize({width:320,height:652})
  await ready("/admin/bookings#google")
  assert.equal(await page.locator("#google, #reservation-emails, #refunds").count(),0)
  assert.ok(await page.locator('form[action="/admin/bookings/create"] button').isEnabled())
  await page.keyboard.press("Control+k")
  const options = await page.locator(".studio-result-text").allTextContents()
  assert.ok(options.includes("Upload media") && options.includes("New class"))
  assert.equal(options.some(t=>/Stripe keys|webhook|Google Calendar|refunds|New invitation|reservation emails/i.test(t)),false)
  await page.keyboard.press("Escape")
  await ready("/admin/invitations")
  assert.equal(await page.locator("#new-invitation button[type=submit], #invitation-name").count(),0)
  await page.locator("#ticket-price").fill("65")
  await page.locator("#referral-fee").fill("5")
  await page.locator("#referral-fee").press("Enter")
  assert.match(await page.locator("#invitation-preview").innerText(),/£60\.00/)
  await page.setViewportSize({width:1280,height:800})
  await ready("/admin/stripe#stripe-keys")
  assert.match(await page.locator("#catalogue").innerText(),/Sample pass/)
  assert.equal(await page.locator("#stripe-keys, #webhook, #gift-test").count(),0)
  assert.equal(await page.evaluate(()=>scrollY),0)
  for(const path of ["/admin/secrets","/admin/reservation-emails/test","/admin/invitations","/buy/"+price,"/book"]) {
    assert.equal((await ctx.request.post(path,{maxRedirects:0})).status(),403,path)
  }
  // A connected response must preserve the ordinary Studio controls. The
  // disposable server itself stays isolated, and nothing is submitted.
  await page.route("**/admin/environment.json",route=>route.fulfill({json:{schema:"studio.environment.v1",mode:"connected"}}))
  await page.reload()
  await page.locator("#stripe-keys input[type=password]").first().waitFor()
  assert.equal(await page.locator(".studio-preview-badge, .studio-preview-hint").count(),0)
  await ctx.request.get("/admin/logout",{maxRedirects:0})
  assert.equal((await ctx.request.post("/admin/logout",{headers:{Origin:"https://other.invalid"},maxRedirects:0})).status(),403)
  assert.equal((await ctx.request.get("/admin/environment.json",{maxRedirects:0})).status(),200)
  await page.locator("button.studio-logout").click()
  await page.waitForURL("**/admin/login")
  assert.equal((await ctx.request.get("/admin/environment.json",{maxRedirects:0})).status(),302)
  assert.deepEqual(unexpected,[])
})
